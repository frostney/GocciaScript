unit Goccia.Compiler;
{ Goccia AST -> register bytecode. Lua-style: locals in registers, captured locals reached by closures
  through upvalues that are closed when their scope ends. }
{$mode delphiunicode}{$H+}
{$I Goccia.Checks.inc}
{$MINFPCONSTPREC 64}
{$POINTERMATH ON}

interface

uses
  SysUtils, Classes, Math, Generics.Collections,
  Goccia.AST.Node, Goccia.AST.Expressions, Goccia.AST.Statements, Goccia.Token, Goccia.BigInteger,
  Goccia.ClassMask, Goccia.Modules.Phases, Goccia.SourceMap, Goccia.OrderedStringMap, Goccia.Core, Goccia.Instructions, Goccia.BigIntV;

type
  ECompileError = class(Exception);

  TModuleDeclarationLocation = record
    Line, Column, EndLine, EndColumn: Integer;
  end;
  TModuleDeclarationLocations = array of TModuleDeclarationLocation;
  { an early error the compiler finds (ParseAndCompile reports it as a SyntaxError, like the parser's) }
  EEarlySyntaxError = class(ECompileError)
  public
    Line, Column: Integer;
    { want of memory or of native stack while a regular expression literal was checked, not an error of the source: a
      later compile may pass }
    Transient: Boolean;
    constructor CreateAt(const Msg: UnicodeString; LineNo, ColumnNo: Integer);
  end;
  { a limit of the bytecode or the native stack, reported at the code that meets it as an early error is }
  ELimitSyntaxError = class(EEarlySyntaxError);

procedure RaiseEarlyError(const Msg: UnicodeString; LineNo, ColumnNo: Integer); overload; noinline;
procedure RaiseEarlyError(const Msg: UnicodeString; Node: TGocciaASTNode); overload; noinline;

{ Goal: 0 an isolated function body (preludes, the Function constructor, the embedding host), 1 a Script
  (16.1.7 GlobalDeclarationInstantiation), 2 eval code run in the global environment (19.2.1.3; strict eval
  code is goal 0) }
function CompileProgram(Prog: TGocciaProgram; const SourceName: UnicodeString; ReturnLast: Boolean = False;
  Goal: Integer = 0; const DeclarationLocations: TModuleDeclarationLocations = nil;
  const ProfileSourceName: UnicodeString = ''; SourceMap: TGocciaSourceMap = nil): PFuncTemplate;

threadvar
  { the eval code starts with a "use strict" directive the caller inserted to make it strict: not its value }
  EvalStrictPrefix: Boolean;
  { coverage (Goccia.Embed Coverage): the code carries Istanbul's counters (opCovStmt, opCovBranch, opCovFn at each
    statement, branch path and function entry of the source), which the VM's coverage hook counts }
  CompileCoverage: Boolean;

{ whether coverage covers code of SourceName: a file, <stdin> or the like, not an engine prelude (<goccia:...>) or eval
  code }
function CoverageCoversSource(const SourceName: UnicodeString): Boolean;

{ a lazy stub's function (Goccia.Lazy), from Goccia's parse of its own source range: compiled in a stand-in for its
  enclosing code whose bindings are the stub's upvalues, in the stub's order }
function CompileLazyFunction(const Params: TGocciaParameterArray; Body: TGocciaASTNode; Stub: Pointer;
  const SourceName: UnicodeString): PFuncTemplate;

const
  { The kinds of import that are not of a name, held in an entry's ImportName where a name would be. Each starts with
    a lone surrogate, which no import name holds: a string name in source must be well-formed Unicode (an early error
    says so) and a bytecode file's that is not is refused (ReadModuleInfo refuses one of these texts, VerifyModuleInfo
    any other), so a string import name "*namespace*" imports the export of that name (#3660). A bytecode file holds
    them in another form (Goccia.Artifact's FileImportName). }
  ModNamespace = #$D800'namespace';   { an import or indirect export of a whole module namespace }
  ModDeferNamespace = #$D800'defernamespace';   { import defer * as ns: the deferred namespace (Deferring Module
    Evaluation) }
  ModSource = #$D800'source';   { import source x: the module's source object (Source Phase Imports) }

type
  TModEntry = record
    ExportName, LocalName, Request, ImportName: UnicodeString;
    Slot: Integer;
    SourceLine, SourceColumn: Integer;
  end;
  { 16.2.1.6 the parts of a Source Text Module Record the compiler finds (goal 3): the cell table holds one slot
    per import (0 .. imports - 1) and one per exported local binding }
  TModuleInfo = class
  public
    Requests: array of UnicodeString;
    { where each request's first declaration starts (a host locates a failed import there) }
    RequestLines, RequestColumns: array of Integer;
    Imports: array of TModEntry;
    LocalExports: array of TModEntry;
    IndirectExports: array of TModEntry;
    StarExports: array of UnicodeString;
    { the module requests in source order, one entry per phase: an eager one evaluates its module, a deferred
      one only its asynchronous dependencies (the import defer proposal's [[RequestedModules]] order) }
    EvalOrder: array of record Req: UnicodeString; Eager: Boolean; end;
    HasTLA: Boolean;
    SlotCount: Integer;
    destructor Destroy; override;
    { the first entry of LocalExports (of IndirectExports) whose ExportName is Name, -1 without one. From
      NAME_INDEX_MIN_COUNT entries on the first search builds a table of the names, so a search costs one probe where
      a walk compares Name with every entry before it. Probes: the entries compared }
    function FindLocalExport(const Name: UnicodeString; out Probes: Integer): Integer;
    function FindIndirectExport(const Name: UnicodeString; out Probes: Integer): Integer;
  private
    FLocalIndex, FIndirectIndex: TOrderedStringMap<Integer>;
    { the array each table was built from, by its address and length: a cheap check against an array assigned anew
      or grown since, not against a name written in place. Every writer of the arrays finishes them before the
      first search }
    FLocalIndexed, FIndirectIndexed: Pointer;
    FLocalIndexLen, FIndirectIndexLen: Integer;
    { the first index of each request in Requests, and the phases EvalOrder holds for each request (PHASE_EAGER,
      PHASE_DEFERRED), with the array and length each was built from, as the export tables keep theirs. AddRequest,
      AddEager and AddDeferred add to a table as they append; another writer (a bytecode file's reader) assigns its
      arrays whole before the first search, which builds the table again }
    FRequestIndex, FPhaseIndex: TOrderedStringMap<Integer>;
    FRequestIndexed, FPhaseIndexed: Pointer;
    FRequestIndexLen, FPhaseIndexLen: Integer;
    function PhaseIndexCurrent: Boolean;
    procedure AppendPhase(const R: UnicodeString; Phase: Integer);
  public
    procedure AddRequest(const R: UnicodeString; Line: Integer = 0; Column: Integer = 0);
    procedure AddEager(const R: UnicodeString);
    procedure AddDeferred(const R: UnicodeString);
    function IsEager(const R: UnicodeString): Boolean;
    { the index of R in Requests, -1 when it is none. From NAME_INDEX_MIN_COUNT requests on through a table, as
      FindLocalExport. Probes: the requests compared }
    function FindRequest(const R: UnicodeString; out Probes: Integer): Integer;
    { the phases of R's entries in EvalOrder: PHASE_EAGER, PHASE_DEFERRED, both or 0. From NAME_INDEX_MIN_COUNT
      entries on through a table. Probes: the entries compared }
    function RequestPhases(const R: UnicodeString; out Probes: Integer): Integer;
  end;

  { The index of each string in a TStringList that only grows at its end, kept as the list grows: IndexOf answers what
    the list's own IndexOf answers (the first index, the strings compared as the list holds them) with one probe where
    the list compares the string with every one before it. Below NAME_INDEX_MIN_COUNT strings it asks the list, so
    the list must compare its strings as bytes, as the table does (CaseSensitive, UseLocale off). A module's import
    names, export names and exported locals are such lists, searched once for each name added, and the import
    names again at each use of a name that no scope declares. The table is a TDictionary keyed by the list's own
    byte strings: TOrderedStringMap hashes and compares UTF-16 strings, and a byte string converted to one need
    not compare as its bytes do; THashMap hashes a string key's address. }
  TNameIndex = class
  private
    FList: TStringList;
    FMap: TDictionary<RawByteString, Integer>;
    FIndexed: Integer;
  public
    constructor Create(AList: TStringList);
    destructor Destroy; override;
    { Probes: the strings compared, 1 through the table }
    function IndexOf(const S: AnsiString; out Probes: Integer): Integer;
    { after a change other than an Add at the list's end }
    procedure Reset;
    property List: TStringList read FList;
  end;

const
  NAME_INDEX_MIN_COUNT = 16;
  { TModuleInfo.RequestPhases }
  PHASE_EAGER = 1;
  PHASE_DEFERRED = 2;

{ a lookup among a module's names made outside a compile (the loader's), counted in the compile profile when one is
  being taken }
procedure CountModuleNameLookup(Probes: Integer);
{ the loader's searches among one module's requests, and for a module record, counted as CountModuleNameLookup's }
procedure CountModuleRequestLookup(Probes: Integer);
procedure CountModuleRecordLookup(Probes: Integer);

{ N tagged template site numbers for code read from a bytecode file (Goccia.Artifact): the first of them, or -1 when
  the numbers would not fit an instruction's C operand }
function ReserveTemplateSites(N: Integer): Integer; noinline;
{ code compiled for a bytecode file (On): it names no global lexical binding by its index in this engine's table
  (opGetGLex, opSetGLex), whose numbering another engine does not share; such a binding is found by name at run
  time (opGetGlobal, opSetGlobal) }
procedure SetArtifactCompile(On: Boolean); noinline;
{ whether SetArtifactCompile(True) is in force, for a caller that sets it for a while and puts it back }
function ArtifactCompileOn: Boolean; noinline;
{ CompileCoverage, for another unit }
function CompileCoverageOn: Boolean; noinline;

{ a ModuleRequest Record as a string, its specifier and its type attribute ('' without one) apart: the type's length
  in decimal digits, #1, the type, then the specifier as written. Any specifier, with any code units, and any type
  give a key of their own, which ModuleRequestParts reads back }
function ModuleRequestKey(const Spec, AType: UnicodeString): UnicodeString;
{ the specifier and the type of a key ModuleRequestKey made; False for a string it does not make }
function ModuleRequestParts(const Key: UnicodeString; out Spec, AType: UnicodeString): Boolean;
{ ModuleRequestParts' specifier, the key itself for a string ModuleRequestKey does not make }
function RequestSpecifier(const Key: UnicodeString): UnicodeString;

threadvar
  { goal 4 (a direct eval in function code): the caller's bindings, as Goccia.Compiler's direct-eval sites describe
    them (BuildEvalDesc): entries name #2 kind #2 index #2 flags, each ended by #1 }
  EvalOuterDesc: UnicodeString;
  { 20.2.1.1.1 CreateDynamicFunction: the next function expression is the created function, whose name
    'anonymous' is no binding of its scope }
  DynFuncAnonymous: Boolean;
  { the next tagged template's site number (13.2.8.4: its template object is cached per site and realm) }
  TemplateSiteNext: Integer;
  { goal 3: the module info of the last CompileProgram (the caller owns it), and the module id its templates get }
  LastModuleInfo: TModuleInfo;
  CompilingModuleId: Integer;
  { the templates being made are a prelude's of this kind (TFuncTemplate.Prelude): set by Goccia.Snapshot's
    CompilePrelude, whose compile is not lazy (ParseAndCompile with AsExpression; the snapshot's templates are marked as
    they are read) }
  CompilingPrelude: TPreludeKind;

implementation

uses
  TypInfo, Goccia.SourceSpan, Goccia.Coverage, Goccia.Coverage.Hints, Goccia.Coverage.IgnoredCode, Goccia.Types.LocalType, Goccia.Profiler.Compile, Goccia.VM, Goccia.Lazy, Goccia.PreParse, Goccia.ThreadCleanupRegistry,
  Goccia.NativeLimits, Goccia.ThreadState, Goccia.ProcessEncoding, Goccia.Error.Messages, Goccia.NativeStackBounds,
  Goccia.DiagnosticPaths, Goccia.EngineFault, Goccia.StringHash;

type
  { code through which something other than a function's own instructions could write its locals: a closure (a
    function, arrow, method, accessor or class, declared or an expression), eval (a direct call), arguments (a
    sloppy function's mapped object aliases its parameters) or a with statement }
  TPrivScan = class(TGocciaASTChildVisitor)
  public
    Found: Boolean;
    procedure VisitChild(const ANode: TGocciaASTNode); override;
    procedure EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
      const AFlags: TGocciaASTPartFlags); override;
    procedure LeavePart; override;
  end;

  { an expression that makes a closure (a function, arrow, method, accessor or class) }
  TClosureScan = class(TGocciaASTChildVisitor)
  public
    Found: Boolean;
    procedure VisitChild(const ANode: TGocciaASTNode); override;
    procedure EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
      const AFlags: TGocciaASTPartFlags); override;
    procedure LeavePart; override;
  end;

type
  { finds a try statement with a finally block, one inside a nested function too }
  TFinallyScan = class(TClosureScan)
  public
    procedure VisitChild(const ANode: TGocciaASTNode); override;
  end;

type
  { finds a write of the identifier Name by the expression itself (an update, assignment or destructuring
    assignment; not one in a nested function, which runs only when called) }
  TWriteScan = class(TGocciaASTChildVisitor)
  public
    Name: string;
    Found: Boolean;
    procedure VisitChild(const ANode: TGocciaASTNode); override;
    procedure EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
      const AFlags: TGocciaASTPartFlags); override;
    procedure LeavePart; override;
  end;

type
  { finds a yield or await expression (one inside a nested function too: conservative) }
  TSuspendScan = class(TGocciaASTChildVisitor)
  public
    Found: Boolean;
    procedure VisitChild(const ANode: TGocciaASTNode); override;
    procedure EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
      const AFlags: TGocciaASTPartFlags); override;
    procedure LeavePart; override;
  end;

type
  { the extent of an expression for coverage: the parser gives an operator's node (a binary or conditional
    expression, a call, a member access, an update) the span of its last token or operator, where Babel's node
    runs from its first token to its last. Parenthesized operands count with their parentheses, as Babel's do. }
  TExtentScan = class(TGocciaASTChildVisitor)
  public
    Coords: TGocciaSourceCoordinates;
    Root: TGocciaASTNode;
    Lo, Hi: Integer;
    procedure VisitChild(const ANode: TGocciaASTNode); override;
    procedure EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
      const AFlags: TGocciaASTPartFlags); override;
    procedure LeavePart; override;
  end;

procedure TExtentScan.VisitChild(const ANode: TGocciaASTNode);
var Sp: TGocciaSourceSpan; A, B: Integer;
begin
  if ANode = nil then Exit;
  CountStep;
  Sp := ANode.Span;
  if Sp.Coordinates = Coords then
  begin
    A := Sp.StartOffset;
    B := Sp.EndOffset;
    if (ANode <> Root) and (ANode is TGocciaExpression) and TGocciaExpression(ANode).Parenthesized and
       TGocciaExpression(ANode).HasParenRange then
    begin
      if TGocciaExpression(ANode).ParenStartOffset < A then A := TGocciaExpression(ANode).ParenStartOffset;
      if TGocciaExpression(ANode).ParenEndOffset > B then B := TGocciaExpression(ANode).ParenEndOffset;
    end;
    if B > A then
    begin
      if A < Lo then Lo := A;
      if B > Hi then Hi := B;
    end;
  end;
  { a function, class, object, array or template has brackets of its own: its span is its extent }
  if (ANode is TGocciaFunctionExpression) or (ANode is TGocciaArrowFunctionExpression) or
     (ANode is TGocciaClassExpression) or (ANode is TGocciaObjectExpression) or (ANode is TGocciaArrayExpression) or
     (ANode is TGocciaTemplateWithInterpolationExpression) or (ANode is TGocciaObjectMethodDefinition) then Exit;
  ANode.ForEachChild(Self);
end;

procedure TExtentScan.EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
  const AFlags: TGocciaASTPartFlags);
begin
end;

procedure TExtentScan.LeavePart;
begin
end;

{ where a node is as Babel has it: an expression from its first token to its last, a statement as the parser has it }
procedure CovExtentOf(N: TGocciaASTNode; out StartOffset, EndOffset: Integer);
var Scan: TExtentScan;
begin
  StartOffset := N.Span.StartOffset;
  EndOffset := N.Span.EndOffset;
  if (N.Span.Coordinates = nil) or not (N is TGocciaExpression) then Exit;
  Scan := TExtentScan.Create;
  try
    Scan.Coords := N.Span.Coordinates;
    Scan.Root := N;
    Scan.Lo := StartOffset;
    Scan.Hi := EndOffset;
    N.ForEachChild(Scan);
    StartOffset := Scan.Lo;
    EndOffset := Scan.Hi;
  finally
    Scan.Free;
  end;
end;

function CovLocOf(N: TGocciaASTNode): TGocciaCoverageLoc;
var StartOffset, EndOffset: Integer;
begin
  CovExtentOf(N, StartOffset, EndOffset);
  Result := CoverageLocOfOffsets(N.Span, StartOffset, EndOffset);
end;

function CovStartOf(N: TGocciaASTNode): Integer;
var EndOffset: Integer;
begin
  CovExtentOf(N, Result, EndOffset);
end;

procedure TSuspendScan.VisitChild(const ANode: TGocciaASTNode);
begin
  if (ANode = nil) or Found then Exit;
  CountStep;
  if (ANode is TGocciaYieldExpression) or (ANode is TGocciaAwaitExpression) then
  begin
    Found := True;
    Exit;
  end;
  ANode.ForEachChild(Self);
end;

procedure TSuspendScan.EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
  const AFlags: TGocciaASTPartFlags);
begin
end;

procedure TSuspendScan.LeavePart;
begin
end;

procedure TWriteScan.VisitChild(const ANode: TGocciaASTNode);
begin
  if (ANode = nil) or Found then Exit;
  CountStep;
  if (ANode is TGocciaFunctionExpression) or (ANode is TGocciaArrowFunctionExpression) or
     (ANode is TGocciaObjectMethodDefinition) or (ANode is TGocciaClassExpression) or
     (ANode is TGocciaGetterExpression) or (ANode is TGocciaSetterExpression) then Exit;
  if ((ANode is TGocciaIncrementExpression) and (TGocciaIncrementExpression(ANode).Operand is TGocciaIdentifierExpression)
      and (TGocciaIdentifierExpression(TGocciaIncrementExpression(ANode).Operand).Name = Name)) or
     ((ANode is TGocciaAssignmentExpression) and (TGocciaAssignmentExpression(ANode).Name = Name)) or
     ((ANode is TGocciaCompoundAssignmentExpression) and (TGocciaCompoundAssignmentExpression(ANode).Name = Name)) or
     (ANode is TGocciaDestructuringAssignmentExpression) then
  begin
    Found := True;
    Exit;
  end;
  ANode.ForEachChild(Self);
end;

procedure TWriteScan.EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
  const AFlags: TGocciaASTPartFlags);
begin
end;

procedure TWriteScan.LeavePart;
begin
end;

{ whether E itself writes the identifier N (TWriteScan) }
function WritesName(E: TGocciaASTNode; const N: string): Boolean;
var Sc: TWriteScan;
begin
  Sc := TWriteScan.Create;
  try
    Sc.Name := N;
    Sc.VisitChild(E);
    Result := Sc.Found;
  finally
    Sc.Free;
  end;
end;

procedure TClosureScan.VisitChild(const ANode: TGocciaASTNode);
begin
  if (ANode = nil) or Found then Exit;
  CountStep;
  if (ANode is TGocciaFunctionExpression) or (ANode is TGocciaArrowFunctionExpression) or
     (ANode is TGocciaObjectMethodDefinition) or (ANode is TGocciaClassExpression) or
     (ANode is TGocciaGetterExpression) or (ANode is TGocciaSetterExpression) or
     (ANode is TGocciaClassDeclaration) or
     { a direct eval's code gets the bindings around it }
     ((ANode is TGocciaIdentifierExpression) and (TGocciaIdentifierExpression(ANode).Name = 'eval')) then
  begin
    Found := True;
    Exit;
  end;
  ANode.ForEachChild(Self);
end;

procedure TClosureScan.EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
  const AFlags: TGocciaASTPartFlags);
begin
end;

procedure TClosureScan.LeavePart;
begin
end;

{ 12.7.2 ReservedWord (defined with CheckIdent) }
function IsReservedWord(const N: UnicodeString): Boolean; forward;
{ strict-types: opCheckType's code for a declaration (defined with the strict-types section) }
function StrictTypeCode(const Annotation: string; Init: TGocciaExpression): Integer; forward;
function StrictCodeOf(T: TGocciaLocalType): Integer; forward;

procedure TPrivScan.VisitChild(const ANode: TGocciaASTNode);
begin
  if (ANode = nil) or Found then Exit;
  CountStep;
  if (ANode is TGocciaFunctionExpression) or (ANode is TGocciaArrowFunctionExpression) or
     (ANode is TGocciaObjectMethodDefinition) or (ANode is TGocciaClassExpression) or
     (ANode is TGocciaGetterExpression) or (ANode is TGocciaSetterExpression) or
     (ANode is TGocciaFunctionDeclaration) or (ANode is TGocciaClassDeclaration) or (ANode is TGocciaWithStatement) or
     (ANode is TGocciaClassMethod) or (ANode is TGocciaLazyFunctionBody) or
     (ANode is TGocciaExportFunctionDeclaration) or (ANode is TGocciaExportClassDeclaration) or
     ((ANode is TGocciaIdentifierExpression) and ((TGocciaIdentifierExpression(ANode).Name = 'eval') or
      (TGocciaIdentifierExpression(ANode).Name = 'arguments'))) then
  begin
    Found := True;
    Exit;
  end;
  ANode.ForEachChild(Self);
end;

procedure TPrivScan.EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
  const AFlags: TGocciaASTPartFlags);
begin
end;

procedure TPrivScan.LeavePart;
begin
end;

function MakesClosure(N: TGocciaASTNode): Boolean;
var Sc: TClosureScan;
begin
  Sc := TClosureScan.Create;
  try
    Sc.VisitChild(N);
    Result := Sc.Found;
  finally
    Sc.Free;
  end;
end;

procedure TFinallyScan.VisitChild(const ANode: TGocciaASTNode);
begin
  if (ANode = nil) or Found then Exit;
  CountStep;
  if (ANode is TGocciaTryStatement) and Assigned(TGocciaTryStatement(ANode).FinallyBlock) then Found := True
  else ANode.ForEachChild(Self);
end;

{ whether the finally block B has a finally block inside it. The scan stops at the first one, so that all the scans of
  a nest together read each node once }
function HoldsFinally(B: TGocciaASTNode): Boolean;
var Sc: TFinallyScan;
begin
  Sc := TFinallyScan.Create;
  try
    Sc.VisitChild(B);
    Result := Sc.Found;
  finally
    Sc.Free;
  end;
end;

{ GOCCIA_DUMP=<name part>: the bytecode of each compiled function whose name contains it, on stderr (a debugging aid) }
procedure DumpTemplates(T: PFuncTemplate; const Pat: UnicodeString);
var I: Integer; Q: QWord; Nm: UnicodeString;
begin
  if T = nil then Exit;
  Nm := '';
  if T^.Name <> nil then Nm := StrToUnicode(T^.Name);
  if (Pat = '*') or (Pos(Pat, Nm) > 0) then
  begin
    WriteLn(StdErr, '== ', Nm, ' (params ', T^.NumParams, ', regs ', T^.MaxRegs, ')');
    for I := 0 to T^.CodeLen - 1 do
    begin
      Q := T^.Code[I];
      if InsOp(Q) in [opGetUpv, opSetUpv] then
        WriteLn(StdErr, Format('%4d  %-16s A=%d K=%d', [I, GetEnumName(TypeInfo(TOp), Q and $FF), InsA(Q), InsUpv(Q)]))
      else
        WriteLn(StdErr, Format('%4d  %-16s A=%d B=%d C=%d', [I, GetEnumName(TypeInfo(TOp), Q and $FF),
          (Q shr 8) and $FFFF, (Q shr 24) and $FFFF, SarInt64(Int64(Q), 40)]));
    end;
  end;
  for I := 0 to High(T^.Children) do DumpTemplates(T^.Children[I], Pat);
end;

procedure PatternNames(P: TGocciaDestructuringPattern; L: TStringList); forward;
procedure MarkNamespaceBindings(L: TList<TGocciaASTNode>); forward;

{ the threadvar through a noinline accessor: FPC 3.3.1 b3 miscompiled its plain load in CompileFunction (an
  absolute relocation; t/threads/NOTES.md) }
function CompilingModuleIdOf: Integer; noinline;
begin
  Result := CompilingModuleId;
end;

function CompilingPreludeOf: TPreludeKind; noinline;
begin
  Result := CompilingPrelude;
end;

threadvar
  ArtifactCompile: Boolean;

procedure SetArtifactCompile(On: Boolean);
begin
  ArtifactCompile := On;
end;

function ArtifactCompileOn: Boolean;
begin
  Result := ArtifactCompile;
end;

function CompileCoverageOn: Boolean;
begin
  Result := CompileCoverage;
end;

{ GLexFind for the code being compiled: none for a bytecode file's (SetArtifactCompile) }
function GLexIndex(Key: PStr): Integer; noinline;
begin
  if ArtifactCompile then Exit(-1);
  Result := GLexFind(Key);
end;

function ReserveTemplateSites(N: Integer): Integer;
begin
  if (N < 0) or (Int64(TemplateSiteNext) + N > $7FFFFF) then Exit(-1);
  Result := TemplateSiteNext;
  Inc(TemplateSiteNext, N);
end;

{ the same for EvalStrictPrefix (CompileFunction's plain load of it got the absolute relocation too) }
function EvalStrictPrefixOf: Boolean; noinline;
begin
  Result := EvalStrictPrefix;
end;

procedure ClearEvalStrictPrefix; noinline;
begin
  EvalStrictPrefix := False;
end;
procedure LexNamesOf(L: TList<TGocciaASTNode>; Out_: TStringList); forward;
function NewNameList: TStringList; forward;
procedure CheckStatementBody(S: TGocciaASTNode; IfClause, Strict: Boolean); forward;

{ Dispatch on an AST node's class. A chain of `is` tests costs a class-parent
  walk per test, and a node that matches late fails twenty of them. The cache
  maps an exact class to the index of the first entry it inherits from, which
  is what the chain computed, so subclasses keep their old branch. }
type
  TKindCache = record
    Keys: array[0..511] of TClass;
    Vals: array[0..511] of SmallInt;
    Count: Integer;
  end;

function KindOf(var C: TKindCache; const Classes: array of TClass; Obj: TObject): Integer;
var K: TClass; H, I: Integer;
begin
  K := Obj.ClassType;
  H := Integer((PtrUInt(K) shr 4) and 511);
  while C.Keys[H] <> nil do
  begin
    if C.Keys[H] = K then Exit(C.Vals[H]);
    H := (H + 1) and 511;
  end;
  Result := Length(Classes);
  for I := 0 to High(Classes) do
    if K.InheritsFrom(Classes[I]) then begin Result := I; Break; end;
  if C.Count < 256 then begin C.Keys[H] := K; C.Vals[H] := Result; Inc(C.Count); end;
end;

threadvar
  { thread-owned: what holds of a Pascal class, whichever engine asks }
  ExprKinds: TKindCache;
const
  ExprClasses: array[0..23] of TClass = (TGocciaLiteralExpression, TGocciaIdentifierExpression,
    TGocciaThisExpression, TGocciaBinaryExpression, TGocciaUnaryExpression, TGocciaCallExpression,
    TGocciaNewExpression, TGocciaMemberExpression, TGocciaObjectExpression, TGocciaArrayExpression,
    TGocciaFunctionExpression, TGocciaArrowFunctionExpression, TGocciaObjectMethodDefinition,
    TGocciaClassExpression, TGocciaTargetedAssignmentExpression, TGocciaDestructuringAssignmentExpression,
    TGocciaIncrementExpression, TGocciaTemplateLiteralExpression, TGocciaTemplateWithInterpolationExpression,
    TGocciaTaggedTemplateExpression, TGocciaConditionalExpression, TGocciaSequenceExpression,
    TGocciaNewTargetExpression, TGocciaRegexLiteralExpression);
  { TGocciaYieldExpression and TGocciaAwaitExpression come after these: kind 24 tests them as before }

const
  NO_REG = $FFFF;
  { flags of a direct eval's caller binding (BuildEvalDesc) }
  efConst = 1; efLexical = 2; efSameFunc = 4; efVarLevel = 8; efParamEnv = 16; efFnName = 32; efInitialized = 64;
  { a binding of a catch clause (Annex B.3.4: EvalDeclarationInstantiation does not count it as a conflict) }
  efCatch = 128;
  { a parameter under the body's own variable environment (10.2.11 step 28): an eval var of its name is a new
    binding of that environment, which the body then reads instead }
  efParamBinding = 256;
  { an eval var of the name conflicts though the binding is not efLexical: a function declared in a block of the
    caller's, a lexical binding (14.2.3) that is never uninitialized; or a catch clause's binding that hides one an
    eval var conflicts with (CatchHidesEvalConflict) }
  efEvalConflict = 512;
  RESERVED_HOME = 1;   { offsets after the parameters for non-arrow functions }
  { the offsets a jump's C field holds (InsC reads it as a signed 24-bit number) }
  JUMP_OFFSET_MIN = -(1 shl 23);
  JUMP_OFFSET_MAX = (1 shl 23) - 1;
  { a jump that spans more goes through islands (LayOutIslands): their groups stand before every ISLAND_SPACING-th
    instruction, so a hop spans about that many of the function's instructions and the islands of two groups }
  ISLAND_SPACING = 1 shl 22;

type
  TBinding = record
    Name: UnicodeString;
    Reg: Integer;
    IsConst: Boolean;
    { let, const and class (9.1.1.1): uninitialized from the block's entry until the declaration runs.
      Initialized: the declaration has been compiled, so code compiled after it (closures included) runs after
      it; code before it gets a TDZ check, and HoleNop (the entry placeholder) then stores the hole. }
    IsLexical, Initialized: Boolean;
    HoleNop: Integer;
    IsFnName: Boolean;   { a named function expression's own name: immutable, but assigning it is a TypeError only in strict code }
    { a parameter of a function whose body has a variable environment of its own (HasBodyEvalEnv): the body reaches
      it through that environment, where a non-strict eval's var of the same name shadows it }
    IsParam: Boolean;
    { strict-types: the type every value stored in the binding must have (TYPE_*), 0 for none }
    LType: Byte;
  end;

  TVarTypes = TDictionary<UnicodeString, Byte>;
  TCatchVarTypes = TDictionary<TGocciaTryStatement, Byte>;
  PVarShadow = ^TVarShadow;
  TVarShadow = record
    Statement: TGocciaTryStatement;
    Parent: PVarShadow;
  end;

  TScope = class
    Bindings: array of TBinding;
    Count: Integer;
    { the compile profile (--profile=compile; nil without one): lookups and the bindings each examined }
    Prof: TGocciaCompileProfiler;
    BaseReg: Integer;
    Captured: Boolean;
    IsFunctionTop: Boolean;
    IsSwitch: Boolean;   { a switch's case block: its declarations may be skipped, so reads are always checked }
    { a catch clause's scope: how many of its first bindings are the parameter's (MaxInt while they are declared). Those
      do not conflict with an eval's vars (B.3.4); the ones after them, the block's own declarations, do }
    CatchBindings: Integer;
    { past 8 bindings, Find uses a hash index: slot -> binding index + 1 (bundles have scopes of thousands) }
    Index: array of Integer;
    function Find(const N: UnicodeString): Integer;
    { Find with N's NameHash given (a walk over many scopes hashes the name once) }
    function FindH(const N: UnicodeString; H: Cardinal): Integer;
    procedure Add(const N: UnicodeString; Reg: Integer; IsConst: Boolean);
  end;

  TJumpList = array of Integer;
  { a name's reference (6.2.5), resolved before the value it is assigned runs. Env: the register that holds the with
    object the name was found in, else undefined (-1: no with object can hold it). Found: the register that says
    whether the global environment has the name (-1: its static binding is another), and IC its cache }
  TNameRef = record Env, Found, IC: Integer; end;

  TLoopClosures = (lcUnknown, lcNone, lcSome);

  TLoopInfo = record
    Labels: TStringList;     { labels that name this statement }
    BreakJumps: TJumpList;
    ContJumps: TJumpList;
    IsLoop: Boolean;
    IsSwitch: Boolean;       { with neither set: a labelled statement, which only a break naming its label leaves }
    Node: TGocciaASTNode;    { the loop statement, nil when it is no loop }
    Closures: TLoopClosures; { whether Node makes a closure, scanned at the first jump that asks (EmitCloseLeft) }
    ScopeDepth: Integer;     { scope count when the loop/switch began }
    TryDepth: Integer;
    { the base register of the loop's per-iteration scope when its body makes a closure, else -1: a break or
      continue leaves that scope without its opClose, so it closes from there itself (the scope's Captured flag is
      final only once the whole body is compiled, after a break that comes first) }
    IterBase: Integer;
  end;

  { one way out of a try statement through the shared copy of its finally block: Token says where it goes on after the
    block (LeaveTo), and is the same number for the same way in every try statement of the function }
  TFinallyExit = record
    Token: Integer;
    CheckLine, CheckCol: Integer;   { strict-types: the place of the returned value, which is checked last }
  end;
  TFinallyExits = array of TFinallyExit;

  TFinallyInfo = record
    Block: TGocciaBlockStatement;   { finally body, nil for a catch-only try }
    { with a Block: the ways out that got a copy of it, and the ways out and their jumps to the shared copy }
    Copies: Integer;
    ExcReg: Integer;
    Exits: TFinallyExits;
    ExitJumps: TJumpList;
    ScopeDepth: Integer;
    LoopDepth: Integer;             { with a Block: loop and switch count when the try statement began }
    IterReg: Integer;               { >= 0: a for-of loop's iterator, closed when a jump leaves the loop }
    UsingCap: Integer;              { >= 0: a using block's dispose capability, disposed when a jump leaves it }
    UsingAsync: Boolean;            { the block has an await using: its disposal awaits }
  end;

  TFuncState = class
    Parent: TFuncState;
    Tpl: PFuncTemplate;
    Prof: TGocciaCompileProfiler;   { the compile profile's (nil without one): the upvalue names each lookup scans }
    { Relative[PC]: the instruction's C is a jump offset (PatchTo wrote it), for CompactNops }
    Relative: array of Boolean;
    { FarTarget[PC] - 1: the target of a jump whose offset does not fit C (PatchTo left C 0), 0 for any other
      instruction; empty until the function's first such jump }
    FarTarget: array of Integer;
    Scopes: array of TScope;
    ScopeCount: Integer;
    FreeReg: Integer;
    { while a discarded expression compiles (ExprDiscard, Discards deep): for each register, 2 once an instruction wrote
      it a value of its own making, 1 when only loads of a binding or a constant did, 0 when nothing did, kept from
      TempFloor, the outermost one's first free register, to TempDirty, 1 + the highest register noted since it began;
      TempHigh, the highest FreeReg since then }
    TempWrites: array of Byte;
    Discards, TempHigh, TempFloor, TempDirty: Integer;
    UpvalNames: array of UnicodeString;
    { open-addressing index over UpvalNames (slot = name index + 1), built once there are more than 8: a large
      function's upvalue lookups used to compare every name (5% of compiling a 6.8 MB bundle) }
    UpvalIndex: array of Integer;
    { constants and ICs in use: the template's arrays grow by doubling during compilation (FinishFuncArrays trims
      them), and ConstIndex (open addressing, slot = constant index + 1) finds a repeated constant }
    NConsts, NICs: Integer;
    ConstIndex: array of Integer;
    Loops: array of TLoopInfo;
    LoopCount: Integer;
    Tries: array of TFinallyInfo;
    TryCount: Integer;
    Placeholders: Integer;     { the opNops emitted so far, most of which CompactNops drops (WrittenCode) }
    CheckedReturns: Integer;   { strict-types: the returns through a shared finally block so far (TFinallyExit) }
    IsArrow: Boolean;
    NoArguments: Boolean;
    { 10.4.4 whether a mapped arguments object's aliasing could show: a parameter (registers 1 .. NParamRegs)
      written, or the arguments object used other than by reading its properties }
    NParamRegs: Integer;
    { strict-types: opCheckType's code for the values this function returns, 0 for none (EmitReturnCheck) }
    RetType: Integer;
    ParamWritten, ArgsEscaped: Boolean;
    NoNewTarget: Boolean;   { goal 4: the caller has no non-arrow function around it (new.target a SyntaxError) }
    { goal 4: the eval's caller is a derived class constructor (or an arrow in one), so its this is checked as the
      constructor checks it (opCheckThis: a ReferenceError before super()) }
    DerivedThis: Boolean;
    UsingCapReg: Integer;   { the innermost using block's dispose capability register, -1 none }
    IsStaticBlock: Boolean;   { ClassStaticBlockStatementList: await is reserved in it }   { a field initializer or static block: arguments is a SyntaxError in it and its arrows }
    IsNamespaceBody: Boolean;   { a namespace's body (#1551): this, arguments and new.target are SyntaxErrors in it }
    HomeReg, NewTargetReg: Integer;   { reserved registers, -1 for arrows }
    HomeUsed, NewTargetUsed, ArgsUsed, CtorUsed: Boolean;
    CtorReg: Integer;   { a derived constructor's register for itself (super() in arrows), -1 otherwise }
    ArgsReg: Integer;
    { the opArgCount instructions CompileMember emitted for arguments.length, and the length cache each takes as an
      opGetLength of the arguments object when the function makes one after all (ArgsUsed) }
    ArgLenSites, ArgLenICs: array of Integer;
    PendingLabels: TStringList;
    CurLine: Integer;
    CurCol: Integer;
    VarRegs: array of Integer;   { per register: bindings of the open scopes that use it }
    IsEvalOuter: Boolean;   { goal 4: the stand-in for a direct eval's caller, its bindings the caller's }
    GlobalVarEnv: Boolean;  { goal 4: the caller's variable environment is the global environment (19.2.1.1) }
    { LocalsPrivate's answer (-1 not yet known) and what it scans: the body and its parameters }
    PrivState: Integer;
    PrivBody: TGocciaASTNode;
    PrivNodes: TList<TGocciaASTNode>;
    PrivParamsOk: Boolean;
    { parameter expressions and a non-strict direct eval: the body's variable environment is an object of its own
      ('%evalenvb'), between the parameters and the body (10.2.11 step 28) }
    HasBodyEvalEnv: Boolean;
    CplP1: Integer;         { 1 + the register of the script's completion value (eval code, ReturnLast), 0 none }
    CplSkip: Boolean;       { the next expression statement is EvalStrictPrefix's directive }
    { module code: after each top-level statement the registers above the bindings are cleared, so a value a
      statement read into a temporary and the program then dropped is not kept by the module's frame (which lives
      on while it awaits, and its registers past later statements' are never written again) }
    ClearTemps: Boolean;
    ParamAwait: Boolean;    { compiling an arrow's parameters in a class static block: ArrowParameters[+Await] }
    ParamTDZ: TStringList;  { while parameter initializers compile: the parameters not yet initialized }
    IsLazyOuter: Boolean;   { the stand-in for a lazily compiled function's enclosing code (CompileLazyFunction) }
    function FindUpvalName(const N: UnicodeString): Integer;
    procedure AddUpvalName(const N: UnicodeString);
  end;

  TCompiler = class
    FS: TFuncState;
    SourceName: UnicodeString;
    DeclarationLocations: TModuleDeclarationLocations;
    { the calls in tail position (15.10.1 IsInTailPosition) of the return values being compiled: their opCall gets
      the tail bit (bit 41), which lets the VM reuse the frame. Each return's own calls are pushed on top and taken
      off again once its value is compiled }
    TailCalls: array of TObject;
    TailCallCount: Integer;
    { the compile profile (--profile=compile, Goccia.Profiler.Compile; nil without one): the work each function's
      compile does, and its time, at the line and column the parser recorded it at (ProfLine, ProfCol: the next
      CompileFunction's node, -1 none) }
    Prof: TGocciaCompileProfiler;
    ProfName: UnicodeString;
    ProfLine, ProfCol: Integer;
    ProfPositions: TDictionary<PFuncTemplate, Int64>;
    { the statements and expressions left to compile before the next look at the run's deadline
      (Goccia.NativeLimits CheckCompileLimits) }
    LimitCountdown: Integer;
    { the instructions of this compile's functions but the current one (MaxCode, CompileFunction) }
    OtherCode: Int64;
    { the native stack address the code generation does not go below (NativeStackWalkLimit; 0: unguarded), checked in
      Stmt, ExprTo, BindPattern and MatchTest: every level of the tree goes through one of them. The parser refuses
      source nested too deep for the stack it leaves, but a level can take more stack here than there }
    StackFloor: PtrUInt;
    procedure RaiseStackExhausted(Node: TGocciaASTNode); noinline;
    { one step of a pass over the tree that runs once per function (the declaration and Annex B walks): counts
      LimitCountdown down and looks at the run's limits when it runs out }
    procedure CountStep; inline;
    function ProfAt(N: TGocciaASTNode): TCompiler;
    function Returning(const Annotation: string): TCompiler;
    procedure ProfNameAll(T: PFuncTemplate);
    procedure ProfExpr(E: TGocciaExpression);
    procedure ProfStmt(S: TGocciaASTNode);
  public
    DefaultSuperForward: Boolean;   { next CompileFunction is a default derived constructor }
    { the register (+ 1; 0 none) of the computed key the next anonymous class is named by: named on creation,
      before its static elements run (NamedEvaluation of a class with a key known only at run time) }
    PendingClassNameP1: Integer;
    PendingStrict: Integer;         { -1 inherit, 0 sloppy, 1 strict, for the next CompileFunction }
    ObjLiteralMethod: Boolean;   { the next CompileFunction is an object literal's method or accessor (not strict by itself) }
    NoIdentCheck: Boolean;
    PendingNoArguments: Boolean;
    PendingStaticBlock: Boolean;   { the next CompileFunction is a field initializer or static block (15.7.1: no arguments) }   { a function expression's own name: checked in its own context instead }
    PendingRetType: Integer;       { opCheckType's code for the next CompileFunction's returned values (Returning) }
    ReturnLast: Boolean;            { the script returns the value of its last expression statement }
    Goal: Integer;                  { see CompileProgram; the top level of goals 1 and 2 declares globals }
    { the next CompileFunction's upvalues, in order (a lazy compile: the stub's) }
    PresetUpvals: array of UnicodeString;
    IsEvalCode: Boolean;
    EvalContext: Boolean;   { eval code or a ShadowRealm's evaluate: its early errors say so }
    ModImportNames: TStringList;    { goal 3: local names of imports (slot = index) }
    ModImportIndex: TNameIndex;     { ModImportNames by name, made by the first search (ModImportIndexOf) }
    { goal 4: a direct eval at a module's top level (or a function in its code), which reads the module's imports
      through its cell table as the module does (ModImportNames from the caller's '%modimport' entries) }
    EvalModImports: Boolean;
    ModPublish: TStringList;        { goal 3: exported local bindings (slot = imports + index) }
    CurProg: TGocciaProgram;        { fallback source nodes only read when raising an early error }
    ModDefault: TGocciaExportDefaultDeclaration;
    { 14.11 the with statements being compiled, innermost last: their object's hidden local, function, scope }
    WithNames: array of UnicodeString;
    WithFuncs: array of TFuncState;
    WithScopes: array of Integer;
    { 0 a with statement; 1 the variable environment a non-strict direct eval adds its vars to (19.2.1.3 step 16),
      seen from its function; 2 the same seen from eval code, holding the names its caller's bindings at depth
      above WithDepths don't }
    WithKinds, WithDepths: array of Integer;
    WithCount, WithSerial: Integer;
    { kind 5, a namespace body (#1551): the names the namespace exports, which read and write its object's
      properties wherever the body (or a function in it) declares no binding of the name, and of those the ones a
      const declares }
    WithExports, WithConsts: array of TStringList;
    PendingNsEntry: Integer;   { 1 + the with entry of the namespace whose body the next CompileFunction compiles }
    CurNs: UnicodeString;      { the hidden local holding the object of the namespace whose body is being compiled }
    NsInitializing: Boolean;   { an exported const's initialization is being compiled }
    NextSloppyEval: Boolean;        { the next CompileFunction compiles a function with a non-strict direct eval }
    { 13.3.9 an OptionalChain short-circuits as a whole: ChainLink is set while a chain node's object or callee is
      compiled (that node is a link of the same chain), and a link's ?. jumps join ChainJumps, which the chain's
      outermost node patches to give undefined }
    ChainLink: Boolean;
    ChainJumps: TJumpList;
    { the value of the assignment or update being compiled is unused (an expression statement or a for head's
      init or update): its copy into the destination register can go. Set only for such a top-level node, and
      cleared by CompileAssign / CompileIncrement on entry }
    TopDiscard: Boolean;
    SafeArgsUse: Boolean;   { the arguments load being compiled is a property read's object (no escape) }
    EvalDepth: array of Integer;    { goal 4: per caller binding, how many functions out of the caller it is }
    EvalVarEnv: UnicodeString;      { goal 4: the caller's eval variable environment binding ('' none) }
    EvalEnvNames: TStringList;      { goal 4: the var names the eval code adds to that environment }
    WithIdxScratch: array[0..63] of Integer;            { eval code (direct or indirect): its top level allows no using }
    GlobalTop: Boolean;             { compiling that top level's own statements (not nested functions) }
    AnnexBFuncs: TDictionary<Pointer, Boolean>;   { B.3.2 declarations: copied to their var binding when evaluated }
    InParamInit: Boolean;           { compiling parameter initializers (a direct eval there sees the parameter scope) }
    EvalFlags: array of Integer;    { goal 4: per caller binding (its register in the stand-in), the ef* flags }
    EvalSkipLocal: TStringList;     { goal 4: the eval code's var names its caller already binds (no local of its own) }
    PendingInitStatic: Boolean;     { the next class initializer CompileFunction makes is the static one }
    { coverage: the function the next CompileFunction compiles, as the source writes it (CovFunctionNote): the node's
      start and its identifier's, so the function is registered with Istanbul's decl; PendingCovOn False for code
      that is no function of the source }
    PendingCovOn: Boolean;
    PendingCovSpan: TGocciaSourceSpan;
    PendingCovStart, PendingCovIdStart, PendingCovIdEnd: Integer;
    PendingCovName: string;
    { coverage: the branch whose leaves a logical chain is counting (-1 none) and the next leaf's path; a nested
      logical expression of the chain (CovInnerLogical) joins it }
    CovChainActive: Boolean;
    CovChainBranch, CovChainNext: Integer;
    CovInnerLogical: Boolean;
    { coverage: code the parser made up (an auto-accessor's getter and setter) is no code of the source }
    CovMute: Boolean;
    { this compile only looks for early errors, in the code that never runs as well, and what it makes is dropped
      (CheckUnrunCode) }
    Checking: Boolean;
    { coverage: the directives of function bodies (`"use strict"`), which Istanbul does not count as statements }
    CovDirectives: array of TGocciaASTNode;
    { coverage: the JSX transform's map of the source (nil for a source nothing rewrote), through which each site is
      registered at the file's own line and column, as TranslateTemplatePositions does for the code's positions }
    CovSourceMap: TGocciaSourceMap;
    { coverage: what the source's `istanbul ignore` comments leave out; nil without one }
    CovIgnored: TGocciaCoverageIgnoredCode;
    DeclaringLexical: Boolean;      { HoistBlock's lexical declarations: DeclareInScope marks them }
    { strict-types: the type a simple catch parameter takes from the first typed var of its name in its block
      (B.3.4: that var's initializer stores into the parameter), recorded by the typed var walk (CollectVarNames)
      of the function the try statement is in }
    CatchVarTypes: TCatchVarTypes;
    { emission }
    function Emit(I: QWord): Integer;
    function EmitJ(Op: TOp; A, B: Integer): Integer;
    procedure PatchTo(PC, Target: Integer);
    procedure PatchHere(PC: Integer);
    procedure PatchListHere(const L: TJumpList);
    function Here: Integer;
    function AddConst(V: TValue): Integer;
    function KeptAtom(const S: UnicodeString): PStr;
    function GLexIndexOf(const N: UnicodeString): Integer;
    function AtomConst(const S: UnicodeString): Integer;
    function CheckedAtomConst(const S: UnicodeString; Limit: Integer): Integer;
    function NewIC(const Key: UnicodeString): Integer;
    function SuperIC(const Key: UnicodeString): Integer;
    { registers }
    function AllocReg: Integer;
    function AllocRegs(N: Integer): Integer;
    procedure FreeTo(R: Integer);
    { scopes }
    procedure PushScope(IsTop: Boolean = False);
    procedure PopScope;
    function DeclareLocal(const N: UnicodeString; IsConst: Boolean; Node: TGocciaASTNode): Integer; overload;
    function DeclareLocal(const N: UnicodeString; IsConst: Boolean; LineNo, ColNo: Integer): Integer; overload;
    function DeclareLocalInternal(const N: UnicodeString; IsConst: Boolean): Integer;
    function IsVarReg(Dest: Integer): Boolean;
    function MaySideEffect(E: TGocciaExpression): Boolean;
    function OperandMayChange(Reg: Integer; E: TGocciaExpression): Boolean;
    function DeclareInScope(S: TScope; const N: UnicodeString; IsConst: Boolean; Node: TGocciaASTNode): Integer; overload;
    function DeclareInScope(S: TScope; const N: UnicodeString; IsConst: Boolean; LineNo, ColNo: Integer): Integer; overload;
    function DeclareInScopeInternal(S: TScope; const N: UnicodeString; IsConst: Boolean): Integer;
    function ResolveLocal(F: TFuncState; const N: UnicodeString; out Reg: Integer): Boolean;
    function ResolveUpval(F: TFuncState; const N: UnicodeString): Integer;
    procedure EmitCloseFrom(Depth: Integer);
    procedure EmitCloseLeft(ScopeDepth, LoopDepth: Integer);
    { functions }
    procedure MakeLazyStub(T: PFuncTemplate; const Name: UnicodeString; Id: Integer; IsArrow, IsGenerator,
      IsAsync, IsMethod, IsClassCtor, IsDerived, ObjMeth, NoArgs, StaticBlk: Boolean);
    function CompileFunction(const Name: UnicodeString; const Params: TGocciaParameterArray; Body: TGocciaASTNode;
      IsArrow, IsMethod, IsClassCtor, IsDerived, IsGenerator, IsAsync: Boolean; FieldInit: TGocciaClassDefinition = nil;
      BodyNodes: TList<TGocciaASTNode> = nil): PFuncTemplate;
    function ChildIndex(T: PFuncTemplate): Integer;
    procedure EmitClosure(Dest: Integer; T: PFuncTemplate);
    { statements }
    procedure Stmt(S: TGocciaASTNode);
    procedure FinallyStmt(B: TGocciaASTNode);
    procedure StmtLabeled(St: TGocciaStatement);
    function CheckIdentKind(const N: UnicodeString): Integer;
    procedure CheckIdent(const N: UnicodeString; Node: TGocciaASTNode); overload;
    procedure CheckIdent(const N: UnicodeString; LineNo, ColNo: Integer); overload;
    function WithsFor(const N: UnicodeString; var Idx: array of Integer): Integer;
    procedure EmitWithChain(const N: UnicodeString; Dest, ThisReg: Integer; var Ends: TJumpList; ForCall: Boolean = False);
    procedure PushWithEntry(const Nm: UnicodeString; F: TFuncState; Scope, Kind, Depth: Integer);
    procedure CompileWith(S: TGocciaWithStatement);
    procedure LoadIdentStatic(const N: UnicodeString; Dest: Integer; Node: TGocciaASTNode);
    procedure LoadIdentInternal(const N: UnicodeString; Dest: Integer);
    { N's static binding, the one outside every with object, is the global environment's: no local, upvalue, import,
      arguments object or global lexical }
    function IsGlobalRef(const N: UnicodeString): Boolean;
    procedure StoreIdentStatic(const N: UnicodeString; Src: Integer; IsInit: Boolean; Resolved: Boolean = False);
    procedure LoadIdentThis(const N: UnicodeString; Dest, ThisReg: Integer; ForCall: Boolean; Node: TGocciaASTNode);
    { a module's imports are names here: the module's code, or a direct eval's at its top level }
    function ModImportsVisible: Boolean;
    function ModImportSlot(const N: UnicodeString): Integer;
    { ModImportNames.IndexOf(N) through ModImportIndex; -1 without the list }
    function ModImportIndexOf(const N: AnsiString): Integer;
    procedure CountModuleName(Probes: Integer); inline;
    procedure EmitModGet(Slot: Integer; Dest: Integer);
    procedure EmitModuleCaches;
    procedure EmitModulePrologue;
    procedure EmitUsingDispose(Cap: Integer; Async: Boolean; ExcReg: Integer);
    procedure CompileUsingList(L: TList<TGocciaASTNode>; Stmts: TObjectList<TGocciaStatement>; Body: Boolean = False);
    procedure CompileUsingDecl(D: TGocciaUsingDeclaration);
    procedure CompileEnum(D: TGocciaEnumDeclaration);
    procedure CompileNamespace(D: TGocciaNamespaceDeclaration);
    procedure CompileNamespaceExportVariables(D: TGocciaNamespaceExportVariables);
    function InNamespaceBody: Boolean;
    procedure RaiseEvalAware(const Msg, What: UnicodeString; Node: TGocciaASTNode; F: TFuncState = nil);
    procedure NotePosition(N: TGocciaASTNode; Always: Boolean);
    { coverage: Istanbul's statement, branch and function sites (Goccia.Coverage) }
    function CovOn: Boolean;
    function CovOnAt(Offset: Integer): Boolean;
    function CovOnNode(N: TGocciaASTNode): Boolean;
    function CovPathIgnored(N: TGocciaASTNode): Boolean;
    procedure CovCount(const Loc: TGocciaCoverageLoc; const OrderLine: Integer; const OrderColumn: Integer);
    procedure CovCountInitializer(Init, Order: TGocciaASTNode; DeclaratorStart: Integer);
    procedure CovCountFieldValue(Value: TGocciaExpression; MemberStart: Integer);
    procedure CovCountNode(N: TGocciaASTNode);
    procedure CovStatement(S: TGocciaASTNode);
    function CovBranch(const BranchType: string; const Loc: TGocciaCoverageLoc;
      const Locs: TGocciaCoverageLocArray): Integer;
    procedure CovPath(Branch, Path: Integer);
    procedure CovDefaultArg(const Start: TGocciaSourceSpan; StartOffset: Integer; Value: TGocciaExpression);
    procedure CovPatternDefault(P: TGocciaAssignmentDestructuringPattern);
    procedure CovFunctionNote(const NodeSpan: TGocciaSourceSpan; StartOffset: Integer; const OwnName: string);
    procedure NoteOffset(const Sp: TGocciaSourceSpan; Off: Integer);
    procedure NoteMemberPosition(M: TGocciaMemberExpression);
    procedure NoteCallPosition(Callee: TGocciaExpression; OptionalCall: Boolean);
    function BindingType(const N: UnicodeString): Integer;
    procedure SetBindingType(const N: UnicodeString; Code: Integer);
    procedure FinishMappedArgTypes(PC: Integer);
    procedure RecordCallSite(Callee: TGocciaExpression);
    function ParamInTDZ(const N: UnicodeString; Reg: Integer): Boolean;
    procedure FinallyOnExit(TryIndex: Integer);
    procedure MarkIterationScope(Body: TGocciaASTNode);
    procedure EmitIntrinsic(Idx, Base, Argc: Integer);
    procedure CompileKeyedValue(Init: TGocciaExpression; V, K: Integer);
    procedure EmitDecoratedFieldValue(D, V: Integer);
    procedure EmitDecoratedFieldExtra(D: Integer);
    procedure EvalDecorators(const Decs: TGocciaDecoratorList; const Prefix: UnicodeString; Strict: Boolean);
    procedure ApplyElementDecorators(Def: TGocciaClassDefinition; I: Integer);
    procedure CollectMatchNames(P: TGocciaMatchPattern; Names: TStringList);
    procedure DeclareMatchBindings(P: TGocciaMatchPattern);
    procedure StoreMatchBinding(const N: UnicodeString; Src: Integer);
    procedure MatchTest(Subj: Integer; P: TGocciaMatchPattern; var FailL: TJumpList);
    procedure MatchItems(Items: Integer; Elements: TGocciaMatchPatternList; Rest: TGocciaMatchPattern;
      AnyRest: Boolean; var FailL: TJumpList);
    procedure PopMatchScope(var FailL: TJumpList; out J: Integer);
    procedure CompileIs(E: TGocciaIsExpression; Dest: Integer);
    procedure CompileMatch(E: TGocciaMatchExpression; Dest: Integer);
    function HasMatchCondition(E: TGocciaExpression): Boolean;
    procedure MatchCondition(E: TGocciaExpression; var FailL: TJumpList);
    procedure CompileForOfUsingBody(S: TGocciaForOfStatement; V: Integer);
    procedure AddUsingResource(R: Integer; Async: Boolean);
    procedure BeginUsingRegion(Async: Boolean; out Cap, ExcReg, OuterTry, SavedCap: Integer);
    procedure EndUsingRegion(Cap, ExcReg, OuterTry, SavedCap: Integer; Async: Boolean);
    function NewICKey(Key: PStr): Integer;
    procedure ExprToNamed(E: TGocciaExpression; Dest: Integer; const Name: UnicodeString);
    procedure StmtCore(S: TGocciaASTNode);
    procedure StmtNodes(L: TList<TGocciaASTNode>);
    procedure StmtList(L: TObjectList<TGocciaASTNode>); overload;
    procedure StmtList(L: TObjectList<TGocciaStatement>); overload;
    procedure HoistBlock(L: TList<TGocciaASTNode>);
    procedure DeclareGlobals(T: PFuncTemplate; Nodes: TList<TGocciaASTNode>; VarNames: TStringList;
      VarTypes: TVarTypes);
    procedure HoistFunctionsIn(Nodes: array of TGocciaASTNode);
    procedure CollectVarNames(N: TGocciaASTNode; Names: TStringList; Types: TVarTypes = nil;
      Shadows: PVarShadow = nil); noinline;   { inlined, its threadvar cache trips the FPC TLS miscompile }
    { B.3.2: the block-level function declarations of a non-strict body that also get a var binding (their names
      into Names, the declarations into AnnexBFuncs); TopLex the names a var could not share at the top }
    procedure NoteLegacyArgumentsRead(O: TGocciaExpression);
    procedure CollectAnnexB(Nodes: TList<TGocciaASTNode>; TopLex, Names: TStringList);
    procedure AnnexBWalk(N: TGocciaASTNode; Encl, Names: TStringList);
    procedure AnnexBWalkInto(N: TGocciaASTNode; Encl, Names: TStringList);
    procedure AnnexBWalkList(L: TList<TGocciaASTNode>; Encl, Names: TStringList);
    procedure AnnexBWalkListOf(L: TList<TGocciaASTNode>; Encl, Names: TStringList);
    procedure EmitAnnexBCopy(FD: TGocciaFunctionDeclaration);
    procedure EmitSuperSet(const Key: UnicodeString; KeyExpr, Value: TGocciaExpression; Dest: Integer;
      SuperNode: TGocciaASTNode);
    function LastChildUsesHome: Boolean;
    procedure CompileDeleteIdent(const N: UnicodeString; Dest: Integer);
    function BuildEvalDesc: UnicodeString;
    function CatchHidesEvalConflict(const N: UnicodeString; At: Integer): Boolean;
    { a direct eval at a Script's (or global eval code's) top level that sees more than the Script's own
      declarations (TopLevelEvalSees): those bindings and this, and in non-strict code the global environment as the
      eval's variable environment }
    function BuildEvalDescTop: UnicodeString;
    function TopLevelBlockBindings: Boolean;
    function TopLevelEvalSees(I, J: Integer): Boolean;
    function EmitConstStore(const N: UnicodeString): Boolean;
    procedure EvalDeclarations(Nodes: TList<TGocciaASTNode>; Names: TStringList; Strict: Boolean);
    function EvalOuterFlags(const N: UnicodeString): Integer;
    { goal 4: stores R to the variable-environment binding of N that a catch binding of the caller hides (B.3.4):
      the caller's var ('%var N'), or the eval variable environment's when the caller has none. False when no catch
      binding hides N }
    function StoreEvalVarBinding(const N: UnicodeString; R: Integer): Boolean;
    procedure CollectVarNamesOf(N: TGocciaASTNode; Names: TStringList; Types: TVarTypes; Shadows: PVarShadow);
    procedure CompileSkipped(S: TGocciaSkippedStatement);
    procedure CompileErasedMembers(Def: TGocciaClassDefinition; Derived: Boolean);
    procedure CompileVarDecl(D: TGocciaVariableDeclaration);
    procedure CompileIf(S: TGocciaIfStatement);
    procedure CompileFor(S: TGocciaForStatement);
    procedure CompileWhile(S: TGocciaWhileStatement);
    procedure CompileDoWhile(S: TGocciaDoWhileStatement);
    procedure CompileForOf(S: TGocciaForOfStatement);
    procedure CompileForAwaitOf(S: TGocciaForOfStatement);
    procedure EmitAsyncIterClose(It, Tmp: Integer);
    procedure CompileForIn(S: TGocciaForInStatement);
    procedure ForHeadExpr(E: TGocciaExpression; Dest: Integer; IsVar: Boolean; const BName: UnicodeString;
      Pat: TGocciaDestructuringPattern; Node: TGocciaASTNode);
    procedure CompileSwitch(S: TGocciaSwitchStatement);
    procedure CompileTry(S: TGocciaTryStatement);
    procedure ClearDeadAtSuspension(Dest, Operand: Integer);
    function TailEligible: Boolean;
    procedure EmitReturnCheck(Reg, Line, Col: Integer);
    procedure EmitReturnUndefined(Line, Col: Integer);
    procedure CollectTailCalls(E: TGocciaExpression);
    function IsTailCall(N: TObject): Boolean;
    procedure CompileReturn(S: TGocciaReturnStatement);
    procedure CompileBreakContinue(IsBreak: Boolean; const Lbl: UnicodeString; Node: TGocciaASTNode);
    procedure CompileClass(Def: TGocciaClassDefinition; ClassNode: TGocciaASTNode; Dest: Integer;
      const NameHint: UnicodeString = '');
    { 15.7.1 a class head (heritage, computed keys) is strict mode code: in non-strict code, run as a strict
      arrow called at once }
    procedure ClassHeadExprTo(E: TGocciaExpression; Dest: Integer);
    procedure CompileFieldValue(V: TGocciaExpression; Dest: Integer; const Name: UnicodeString);
    procedure EmitPrivateMethods(Def: TGocciaClassDefinition; Obj: Integer; Static: Boolean);
    procedure EmitClassInit(Def: TGocciaClassDefinition; Static: Boolean);
    procedure CompilePrivateGet(E: TGocciaPrivateMemberExpression; Dest: Integer; ThisDest: Integer = -1);
    function InDerivedCtor: Boolean;
    function MaxCode: Int64;
    procedure LoadThis(Dest: Integer);
    procedure BeginLoop(Loop: TGocciaASTNode; IsSwitch: Boolean = False);
    procedure EndLoop(ContTarget, BreakTarget: Integer);
    function EmitFinallyUnwind(ToTryDepth, ValueReg: Integer; const Way: TFinallyExit): Boolean;
    procedure EnterSharedFinally(TryIndex, ValueReg: Integer);
    procedure LeaveTo(const Way: TFinallyExit; ValueReg: Integer);
    procedure EmitFinallyExits(const Left: TFinallyInfo; TokReg: Integer);
    function WayOut(Token: Integer): TFinallyExit;
    { expressions }
    procedure ExprTo(E: TGocciaExpression; Dest: Integer);
    procedure CompileConditional(C: TGocciaConditionalExpression; Dest: Integer);
    procedure RaiseUnsupported(const AWhat: UnicodeString; N: TObject);
    function ExprAny(E: TGocciaExpression): Integer;
    procedure ExprDiscard(E: TGocciaExpression);
    function IsAssignment(E: TGocciaExpression): Boolean;
    procedure NoteTempWrite(I: QWord);
    function IsDiscardable(E: TGocciaExpression): Boolean;
    function IsPreludeDefine(E: TGocciaExpression): Boolean;
    procedure CompilePreludeDefine(E: TGocciaCallExpression; Dest: Integer);
    function PureRead(E: TGocciaExpression): Boolean;
    function StableBase(E: TGocciaExpression): Boolean;
    function LocalsPrivate: Boolean;
    function OwnBase(E: TGocciaExpression; K, V: TGocciaExpression): Boolean;
    function NewICSlot: Integer;
    procedure BranchFalse(E: TGocciaExpression; var L: TJumpList);
    procedure BranchTrue(E: TGocciaExpression; var L: TJumpList);
    procedure LoadIdent(const N: UnicodeString; Dest: Integer; Node: TGocciaASTNode);
    { the binding N resolves to (this function's scopes, then the enclosing functions') }
    function FindBinding(const N: UnicodeString; out F: TFuncState; out S: TScope; out J: Integer): Boolean;
    { N is a lexical binding whose declaration has not been compiled yet: a read or write here needs the TDZ
      check (its scope's entry then stores the hole) }
    function InTDZ(const N: UnicodeString): Boolean;
    function BindingIsConst(const N: UnicodeString): Boolean;
    procedure MarkInitialized(const N: UnicodeString);
    procedure StoreIdent(const N: UnicodeString; Src: Integer; IsInit: Boolean; Node: TGocciaASTNode;
      Resolved: Boolean = False);
    procedure CompileBinary(E: TGocciaBinaryExpression; Dest: Integer);
    procedure CompileUnary(E: TGocciaUnaryExpression; Dest: Integer);
    function ArgumentsBound: Boolean;
    procedure NoteWrite(const N: UnicodeString);
    function ImplicitArgumentsFirst: Boolean;
    function NoteWriteB(const N: UnicodeString): Boolean;
    function CompileMethodRef(E: TGocciaExpression; Base: Integer): Boolean;
    procedure CompileCall(E: TGocciaCallExpression; Dest: Integer);
    procedure CompileNew(E: TGocciaNewExpression; Dest: Integer);
    function CompileArgs(Args: TObjectList<TGocciaExpression>; Base: Integer; out Spread: Boolean;
      CallNode: TGocciaASTNode): Integer;
    procedure CompileMember(E: TGocciaMemberExpression; Dest: Integer);
    function ChainBegin(var Saved: TJumpList): Boolean;
    function ChainLand: Integer;
    procedure ChainEnd(IsLink: Boolean; var Saved: TJumpList; Dest: Integer);
    procedure ChainObject(E: TGocciaExpression);
    procedure ChainAdd(J: Integer);
    procedure CompileObject(E: TGocciaObjectExpression; Dest: Integer);
    procedure CompileArray(E: TGocciaArrayExpression; Dest: Integer);
    procedure CompileAssign(E: TGocciaExpression; Dest: Integer);
    procedure CompileIncrement(E: TGocciaIncrementExpression; Dest: Integer);
    procedure CompileTemplate(E: TGocciaTemplateWithInterpolationExpression; Dest: Integer);
    procedure CompileTagged(E: TGocciaTaggedTemplateExpression; Dest: Integer);
    procedure CompileLiteral(L: TGocciaLiteralExpression; Dest: Integer);
    procedure CompileFuncExpr(E: TGocciaExpression; Dest: Integer; const NameHint: UnicodeString = '');
    procedure LoadNumber(D: Double; Dest: Integer);
    procedure LoadString(const S: UnicodeString; Dest: Integer);
    function BinOpFor(T: TGocciaTokenType): TOp;
    procedure CompileSuperMember(const Key: UnicodeString; KeyExpr: TGocciaExpression; Dest: Integer;
      SuperNode: TGocciaASTNode);
    procedure EvalSuperRef(const Key: UnicodeString; KeyExpr: TGocciaExpression; var Base, KeyOp: Integer;
      SuperNode: TGocciaASTNode);
    procedure StoreIdentRef(const N: UnicodeString; const Rf: TNameRef; Src: Integer; Resolved: Boolean = False);
    procedure StoreRefStatic(const N: UnicodeString; const Rf: TNameRef; Src: Integer; Resolved: Boolean);
    function NeedsResolve(const N: UnicodeString): Boolean;
    procedure ResolveName(const N: UnicodeString; Node: TGocciaASTNode; out Rf: TNameRef);
    function HomeRegister(SuperNode: TGocciaASTNode): Integer;
    function NewTargetRegister: Integer;
    function NewTargetOutside: Boolean;
    function NewTargetFromArrow: Boolean;
    { patterns }
    procedure BindPattern(P: TGocciaDestructuringPattern; Src: Integer; Declare: Boolean; IsConst: Boolean);
    procedure AssignToTarget(T: TGocciaExpression; Src: Integer);
    procedure DeclarePatternNames(P: TGocciaDestructuringPattern; IsConst: Boolean);
  public
    { frees the goal-4 name lists (what a compile error left of them) and AnnexBFuncs }
    destructor Destroy; override;
  end;

{ seeded, so that a script cannot choose names that share a slot (#3661) }
function NameHash(const N: UnicodeString): Cardinal; inline;
begin
  Result := HashUnicodeString(N);
end;

function TFuncState.FindUpvalName(const N: UnicodeString): Integer;
var I, Mask, H: Integer;
begin
  if Length(UpvalIndex) = 0 then
  begin
    for I := 0 to High(UpvalNames) do
    begin
      if Prof <> nil then Prof.Count(ccUpvalueListProbes);
      if UpvalNames[I] = N then Exit(I);
    end;
    Exit(-1);
  end;
  Mask := High(UpvalIndex);
  H := Integer(NameHash(N) and Cardinal(Mask));
  { the hashed index: its bucket, one probe }
  if Prof <> nil then Prof.Count(ccUpvalueListProbes);
  while UpvalIndex[H] <> 0 do
  begin
    if UpvalNames[UpvalIndex[H] - 1] = N then Exit(UpvalIndex[H] - 1);
    H := (H + 1) and Mask;
  end;
  Result := -1;
end;

procedure TFuncState.AddUpvalName(const N: UnicodeString);
var I, Mask, H, Cap, Count: Integer;
begin
  SetLength(UpvalNames, Length(UpvalNames) + 1);
  UpvalNames[High(UpvalNames)] := N;
  Count := Length(UpvalNames);
  if Count <= 8 then Exit;
  if Count * 2 > Length(UpvalIndex) then
  begin
    Cap := 32;
    while Cap < Count * 4 do Cap := Cap * 2;
    UpvalIndex := nil;
    SetLength(UpvalIndex, Cap);
    Mask := Cap - 1;
    for I := 0 to Count - 1 do
    begin
      H := Integer(NameHash(UpvalNames[I]) and Cardinal(Mask));
      while UpvalIndex[H] <> 0 do H := (H + 1) and Mask;
      UpvalIndex[H] := I + 1;
    end;
    Exit;
  end;
  Mask := High(UpvalIndex);
  H := Integer(NameHash(N) and Cardinal(Mask));
  while UpvalIndex[H] <> 0 do H := (H + 1) and Mask;
  UpvalIndex[H] := Count;
end;

function TScope.Find(const N: UnicodeString): Integer;
begin
  if Length(Index) = 0 then Result := FindH(N, 0) else Result := FindH(N, NameHash(N));
end;

function TScope.FindH(const N: UnicodeString; H: Cardinal): Integer;
var I, Mask, L: Integer;
begin
  if Prof <> nil then Prof.Count(ccLocalLookups);
  if Length(Index) = 0 then
  begin
    { names of other lengths are told apart without the string compare's call }
    L := Length(N);
    for I := Count - 1 downto 0 do
    begin
      if Prof <> nil then Prof.Count(ccLocalLookupProbes);
      if (Pointer(Bindings[I].Name) = Pointer(N)) or ((Length(Bindings[I].Name) = L) and (Bindings[I].Name = N)) then
        Exit(I);
    end;
    Exit(-1);
  end;
  Mask := High(Index);
  I := Integer(H and Cardinal(Mask));
  { the hashed index: its bucket, one probe, so that the count does not depend on the seed }
  if Prof <> nil then Prof.Count(ccLocalLookupProbes);
  while Index[I] <> 0 do
  begin
    if (Pointer(Bindings[Index[I] - 1].Name) = Pointer(N)) or (Bindings[Index[I] - 1].Name = N) then
      Exit(Index[I] - 1);
    I := (I + 1) and Mask;
  end;
  Result := -1;
end;

procedure TScope.Add(const N: UnicodeString; Reg: Integer; IsConst: Boolean);
var I, Mask, H, Cap: Integer;
begin
  if Count >= Length(Bindings) then SetLength(Bindings, Count * 2 + 4);
  Bindings[Count].Name := N;
  Bindings[Count].Reg := Reg;
  Bindings[Count].IsConst := IsConst;
  Bindings[Count].IsLexical := False;
  Bindings[Count].Initialized := True;
  Bindings[Count].HoleNop := -1;
  Bindings[Count].LType := 0;
  Bindings[Count].IsParam := False;
  Inc(Count);
  if Count <= 8 then Exit;
  if Count * 2 > Length(Index) then
  begin
    { (re)build at twice the size: names are unique within a scope }
    Cap := 32;
    while Cap < Count * 4 do Cap := Cap * 2;
    Index := nil;
    SetLength(Index, Cap);
    Mask := Cap - 1;
    for I := 0 to Count - 1 do
    begin
      H := Integer(NameHash(Bindings[I].Name) and Cardinal(Mask));
      while Index[H] <> 0 do H := (H + 1) and Mask;
      Index[H] := I + 1;
    end;
    Exit;
  end;
  Mask := High(Index);
  H := Integer(NameHash(N) and Cardinal(Mask));
  while Index[H] <> 0 do H := (H + 1) and Mask;
  Index[H] := Count;
end;

{ ---------------- emission ---------------- }

const
  INSTRUCTION_BYTES = SizeOf(QWord) + 2 * SizeOf(Integer);   { an instruction's in Code, Lines and Cols }

{ the number of instructions the current function can have under the engine's memory limit. A compile takes its memory
  outside the heap, so its code is compared with the limit by itself; the arrays' unused ends do not count }
function TCompiler.MaxCode: Int64;
begin
  if HeapCeiling > 0 then Result := HeapCeiling div INSTRUCTION_BYTES - OtherCode else Result := High(Integer);
end;

{ the instructions F has so far, without its placeholders. One that was filled in is missing here, so this can be too
  few; CompileFunction compares the code once more when it is finished }
function WrittenCode(F: TFuncState): Integer; inline;
begin
  Result := F.Tpl^.CodeLen - F.Placeholders;
end;

function TCompiler.Emit(I: QWord): Integer;
var T: PFuncTemplate; Live: Integer; Room: Int64;
begin
  T := FS.Tpl;
  { an await only suspends an async function: one anywhere else would end its frame without a completion (as a
    module's top-level await did when the module was not compiled async) }
  if ((TOp(I and $FF) = opAwait) or (TOp(I and $FF) = opYieldStarAsync)) and not T^.IsAsync and
    { code that never runs does not make its module async }
    not Checking then
    raise ECompileError.Create('internal: await compiled outside an async function');
  { A suspending instruction carries in C how many registers are live across it: those the allocator holds
    (it frees registers last in, first out, so none above FreeReg is read again before it is written) and those
    the instruction itself uses. A suspension saves only these. }
  case TOp(I and $FF) of
    opNop: Inc(FS.Placeholders);
    opYield, opAwait, opYieldStar, opYieldStarAsync, opGenStart:
      if (I shr 40) = 0 then
      begin
        Live := Max(FS.FreeReg, Integer((I shr 8) and $FFFF) + 1);
        case TOp(I and $FF) of
          opYieldStar: Live := Max(Live, Integer((I shr 24) and $FFFF) + 4);
          opYieldStarAsync: Live := Max(Live, Integer((I shr 24) and $FFFF) + 5);
        else Live := Max(Live, Integer((I shr 24) and $FFFF) + 1);
        end;
        I := I or (QWord(Live) shl 40);
      end;
  end;
  if FS.Discards > 0 then NoteTempWrite(I);
  if T^.CodeLen >= Length(T^.Code) then
  begin
    { near the limit the arrays grow by what it leaves, not to twice their length }
    Room := Min(T^.CodeLen + 64, MaxCode - WrittenCode(FS));
    if Room <= 0 then raise EHeapExternalMemoryLimit.Create(SErrorMemoryLimitExceeded);
    SetLength(T^.Code, T^.CodeLen + Room);
    SetLength(T^.Lines, Length(T^.Code));
    SetLength(T^.Cols, Length(T^.Code));
  end;
  T^.Code[T^.CodeLen] := I;
  T^.Lines[T^.CodeLen] := FS.CurLine;
  T^.Cols[T^.CodeLen] := FS.CurCol;
  Result := T^.CodeLen;
  Inc(T^.CodeLen);
end;

function TCompiler.EmitJ(Op: TOp; A, B: Integer): Integer;
begin
  Result := Emit(Ins(Op, A, B, 0));
end;

procedure TCompiler.PatchTo(PC, Target: Integer);
var I: QWord; Off: Integer;
begin
  I := FS.Tpl^.Code[PC];
  Off := Target - (PC + 1);
  { an offset C cannot hold is kept aside (CompactNops lays the jump out through islands), never written wrapped }
  if (Off < JUMP_OFFSET_MIN) or (Off > JUMP_OFFSET_MAX) then
  begin
    if PC >= Length(FS.FarTarget) then SetLength(FS.FarTarget, Max(PC + 1, Length(FS.FarTarget) * 2 + 64));
    FS.FarTarget[PC] := Target + 1;
    Off := 0;
  end
  else if PC < Length(FS.FarTarget) then FS.FarTarget[PC] := 0;
  FS.Tpl^.Code[PC] := (I and $000000FFFFFFFFFF) or (QWord(Off and $FFFFFF) shl 40);
  if PC >= Length(FS.Relative) then SetLength(FS.Relative, Max(PC + 1, Length(FS.Relative) * 2 + 64));
  FS.Relative[PC] := True;
end;

{ one step of a pass over a list that runs again each time its block compiles (a block in a finally clause can compile
  several times): Steps, the pass's own countdown, starts at COMPILE_LIMIT_STEPS, so a short list looks
  at nothing and the Stmt and ExprTo looks that follow stay the compile's only regular ones }
procedure ListStep(var Steps: Integer); inline;
begin
  Dec(Steps);
  if Steps <= 0 then CheckCompileLimits(Steps);
end;

{ CompactNops for a function with a jump whose offset C cannot hold (PatchTo's FarTarget). The no-ops go as
  CompactNops drops them, and every jump that still spans more than C holds goes through islands: groups of opJmp
  standing before every ISLAND_SPACING-th instruction (counted once the no-ops are gone). A group is an opJmp over
  the group, which the code before it runs, then one island for each target that far jumps cross the group to: an
  opJmp to that target's island in the next group on the way, or to the target itself. A far jump goes to the island
  of the first group on its way, hops from island to island and arrives at its target with nothing else run; the far
  jumps to one target in one direction share their islands, as they share the target. No hop spans more than
  ISLAND_SPACING + 1 instructions (the one more where a group moved past an opEvalHint's call, below) and the
  islands of the groups at its ends. Every other instruction keeps its order and its operands, and a jump to an
  instruction still lands on it, never on the group before it. A jump that the groups it crosses make too long goes
  through islands too, until none is left. A group never stands after an opEvalHint, whose call must follow it
  directly. A hop that still does not fit (millions of targets crossing one group) refuses the function. Each loop
  over the code, the far jumps or the islands looks at the run's limits every COMPILE_LIMIT_STEPS steps (ListStep):
  a stop leaves T as it was. }
procedure LayOutIslands(T: PFuncTemplate; const Relative: array of Boolean; const FarTarget: array of Integer);
var
  N, K, I, B, G, NG, J, NF, NC, C, E, Pos, Total, Dest, Steps: Integer;
  Base: array of Integer;   { Base[I]: instruction I's index once the no-ops are gone (a no-op's: the next one's) }
  Orig: array of Integer;   { Orig[B]: the instruction at index B once the no-ops are gone }
  Tgt: array of Integer;    { Tgt[B]: the jump's target as such an index, -1 for any other instruction }
  Far: array of Boolean;    { the jump goes through islands }
  GPos: array of Integer;   { GPos[G]: the index (no-ops gone) of the instruction group G stands before }
  Cnt, Pre, Fill: array of Integer;   { Cnt[G]: the islands of group G; Pre[G]: the words of the groups before G }
  FL: array of Integer;     { the far jumps, by target and direction }
  { a chain: the islands of one target and direction, in groups ChG0[C] .. ChG1[C]; ChOff[C]: their first in Isl }
  ChG0, ChG1, ChOff, Isl: array of Integer;
  NewCode: array of QWord;
  NewLines, NewCols: array of Integer;
  Changed: Boolean;

  { the groups standing before an instruction at or below index X (no-ops gone) }
  function GroupsUpTo(X: Integer): Integer;
  var L, H, M: Integer;
  begin
    L := 0; H := NG;
    while L < H do
    begin
      M := (L + H) shr 1;
      if GPos[M] <= X then L := M + 1 else H := M;
    end;
    Result := L;
  end;

  function GroupWords(G: Integer): Integer;
  begin
    if Cnt[G] > 0 then Result := Cnt[G] + 1 else Result := 0;
  end;

  { the final index of the instruction at index X (no-ops gone) }
  function NewIdx(X: Integer): Integer;
  begin
    Result := X + Pre[GroupsUpTo(X)];
  end;

  function Fits(Off: Int64): Boolean;
  begin
    Result := (Off >= JUMP_OFFSET_MIN) and (Off <= JUMP_OFFSET_MAX);
  end;

  function Forward(B: Integer): Boolean;
  begin
    Result := Tgt[B] > B;
  end;

  { far jump B's chain key: its target, then its direction }
  function KeyOf(B: Integer): Int64;
  begin
    Result := Int64(Tgt[B]) * 2 + Ord(not Forward(B));
  end;

  procedure SortFar(L, R: Integer);
  var I, J, X: Integer; P: Int64;
  begin
    while L < R do
    begin
      P := KeyOf(FL[(L + R) shr 1]);
      I := L; J := R;
      repeat
        ListStep(Steps);
        while KeyOf(FL[I]) < P do
        begin
          ListStep(Steps);
          Inc(I);
        end;
        while KeyOf(FL[J]) > P do
        begin
          ListStep(Steps);
          Dec(J);
        end;
        if I <= J then
        begin
          X := FL[I]; FL[I] := FL[J]; FL[J] := X;
          Inc(I); Dec(J);
        end;
      until I > J;
      { the smaller part recursively, the larger one in the loop }
      if J - L < R - I then
      begin
        SortFar(L, J);
        L := I;
      end
      else
      begin
        SortFar(I, R);
        R := J;
      end;
    end;
  end;

  { the far jumps, sorted, and their chains: each run of one key spans the groups between its target and the
    farthest of its jumps }
  procedure BuildChains;
  var B, I, J, Lo, Hi: Integer;
  begin
    NF := 0;
    for B := 0 to K - 1 do
    begin
      ListStep(Steps);
      if Far[B] then Inc(NF);
    end;
    SetLength(FL, NF);
    NF := 0;
    for B := 0 to K - 1 do
    begin
      ListStep(Steps);
      if Far[B] then begin FL[NF] := B; Inc(NF); end;
    end;
    if NF > 1 then SortFar(0, NF - 1);
    SetLength(ChG0, NF); SetLength(ChG1, NF);
    NC := 0;
    I := 0;
    while I < NF do
    begin
      J := I;
      ListStep(Steps);
      while (J + 1 < NF) and (KeyOf(FL[J + 1]) = KeyOf(FL[I])) do
      begin
        ListStep(Steps);
        Inc(J);
      end;
      { the run is sorted by key only: its jumps' order within it does not matter }
      if Forward(FL[I]) then
      begin
        Lo := FL[I];
        for B := I + 1 to J do
        begin
          ListStep(Steps);
          Lo := Min(Lo, FL[B]);
        end;
        Hi := Tgt[FL[I]];
      end
      else
      begin
        Lo := Tgt[FL[I]];
        Hi := FL[I];
        for B := I + 1 to J do
        begin
          ListStep(Steps);
          Hi := Max(Hi, FL[B]);
        end;
      end;
      ChG0[NC] := GroupsUpTo(Lo);
      ChG1[NC] := GroupsUpTo(Hi) - 1;
      Inc(NC);
      I := J + 1;
    end;
  end;

  procedure SetOffset(At, Dest: Integer);
  var Off: Int64;
  begin
    Off := Int64(Dest) - (Int64(At) + 1);
    if not Fits(Off) then
      raise ECompileError.Create('function is too large: a jump spans more instructions than the bytecode can encode');
    NewCode[At] := (NewCode[At] and $000000FFFFFFFFFF) or (QWord(Integer(Off) and $FFFFFF) shl 40);
  end;

  { the line and column a group's words take: those of the instruction the group stands before }
  procedure IslandAt(P, G: Integer);
  var O: Integer;
  begin
    if GPos[G] < K then O := Orig[GPos[G]] else O := Orig[K - 1];
    NewLines[P] := T^.Lines[O];
    if O <= High(T^.Cols) then NewCols[P] := T^.Cols[O] else NewCols[P] := 0;
  end;

begin
  Steps := COMPILE_LIMIT_STEPS;
  N := T^.CodeLen;
  SetLength(Base, N + 1);
  K := 0;
  for I := 0 to N - 1 do
  begin
    ListStep(Steps);
    Base[I] := K;
    if InsOp(T^.Code[I]) <> opNop then Inc(K);
  end;
  Base[N] := K;
  SetLength(Orig, K);
  for I := 0 to N - 1 do
  begin
    ListStep(Steps);
    if InsOp(T^.Code[I]) <> opNop then Orig[Base[I]] := I;
  end;
  SetLength(Tgt, K);
  SetLength(Far, K);
  for B := 0 to K - 1 do
  begin
    ListStep(Steps);
    I := Orig[B];
    Tgt[B] := -1;
    Far[B] := False;
    if (I <= High(Relative)) and Relative[I] then
    begin
      if (I <= High(FarTarget)) and (FarTarget[I] > 0) then J := FarTarget[I] - 1
      else J := I + 1 + InsC(T^.Code[I]);
      if J < 0 then J := 0;
      if J > N then J := N;
      Tgt[B] := Base[J];
      Far[B] := not Fits(Int64(Tgt[B]) - (B + 1));
    end;
  end;
  NG := 0;
  if K > 1 then NG := (K - 1) div ISLAND_SPACING;
  SetLength(GPos, NG);
  for G := 0 to NG - 1 do
  begin
    B := (G + 1) * ISLAND_SPACING;
    while (B < K) and (InsOp(T^.Code[Orig[B - 1]]) = opEvalHint) do Inc(B);
    GPos[G] := B;
  end;
  SetLength(Cnt, NG);
  SetLength(Pre, NG + 1);
  { which jumps go through islands: those too long once the no-ops are gone, then those the groups make too long }
  repeat
    BuildChains;
    for G := 0 to NG - 1 do Cnt[G] := 0;
    for C := 0 to NC - 1 do
    begin
      ListStep(Steps);
      for G := ChG0[C] to ChG1[C] do Inc(Cnt[G]);
    end;
    Pre[0] := 0;
    for G := 0 to NG - 1 do Pre[G + 1] := Pre[G] + GroupWords(G);
    Changed := False;
    for B := 0 to K - 1 do
    begin
      ListStep(Steps);
      if (Tgt[B] >= 0) and not Far[B] and not Fits(Int64(NewIdx(Tgt[B])) - (NewIdx(B) + 1)) then
      begin
        Far[B] := True;
        Changed := True;
      end;
    end;
  until not Changed;
  Total := K + Pre[NG];
  SetLength(NewCode, Total);
  SetLength(NewLines, Total);
  SetLength(NewCols, Total);
  for B := 0 to K - 1 do
  begin
    ListStep(Steps);
    I := Orig[B];
    Pos := NewIdx(B);
    NewCode[Pos] := T^.Code[I];
    NewLines[Pos] := T^.Lines[I];
    if I <= High(T^.Cols) then NewCols[Pos] := T^.Cols[I] else NewCols[Pos] := 0;
  end;
  { each group: the jump over it, then its islands }
  SetLength(Fill, NG);
  for G := 0 to NG - 1 do
    if Cnt[G] > 0 then
    begin
      Pos := GPos[G] + Pre[G];
      NewCode[Pos] := Ins(opJmp, 0, 0, 0);
      SetOffset(Pos, Pos + 1 + Cnt[G]);   { (a group of more islands than a jump can skip is refused here) }
      IslandAt(Pos, G);
      Fill[G] := Pos + 1;
    end;
  SetLength(ChOff, NC);
  J := 0;
  for C := 0 to NC - 1 do
  begin
    ListStep(Steps);
    ChOff[C] := J;
    Inc(J, Max(0, ChG1[C] - ChG0[C] + 1));
  end;
  SetLength(Isl, J);
  for C := 0 to NC - 1 do
    for G := ChG0[C] to ChG1[C] do
    begin
      ListStep(Steps);
      Isl[ChOff[C] + G - ChG0[C]] := Fill[G];
      NewCode[Fill[G]] := Ins(opJmp, 0, 0, 0);
      IslandAt(Fill[G], G);
      Inc(Fill[G]);
    end;
  { the chains' hops (the next group on the way, the target after the last), then each far jump's way in }
  I := 0;
  for C := 0 to NC - 1 do
  begin
    ListStep(Steps);
    B := FL[I];
    for G := ChG0[C] to ChG1[C] do
    begin
      if Forward(B) then
      begin
        if G < ChG1[C] then Dest := Isl[ChOff[C] + G + 1 - ChG0[C]] else Dest := NewIdx(Tgt[B]);
      end
      else if G > ChG0[C] then Dest := Isl[ChOff[C] + G - 1 - ChG0[C]]
      else Dest := NewIdx(Tgt[B]);
      SetOffset(Isl[ChOff[C] + G - ChG0[C]], Dest);
    end;
    while (I < NF) and (KeyOf(FL[I]) = KeyOf(B)) do
    begin
      ListStep(Steps);
      { the first group on the jump's way: after it going forward, at or before it going backward }
      E := GroupsUpTo(FL[I]);
      if not Forward(B) then Dec(E);
      if (E >= ChG0[C]) and (E <= ChG1[C]) then Dest := Isl[ChOff[C] + E - ChG0[C]]
      else Dest := NewIdx(Tgt[B]);   { (none on its way: a far jump crosses a group, so SetOffset refuses it) }
      SetOffset(NewIdx(FL[I]), Dest);
      Inc(I);
    end;
  end;
  for B := 0 to K - 1 do
  begin
    ListStep(Steps);
    if (Tgt[B] >= 0) and not Far[B] then SetOffset(NewIdx(B), NewIdx(Tgt[B]));
  end;
  { (from here T changes, so nothing below looks at the limits) }
  for I := 0 to High(T^.CallSites) do T^.CallSites[I].PC := NewIdx(Base[T^.CallSites[I].PC]);
  T^.Code := NewCode;
  T^.Lines := NewLines;
  T^.Cols := NewCols;
  T^.CodeLen := Total;
end;

{ drops the no-ops a finished function's code still holds (block-entry TDZ placeholders and prologue placeholders
  nothing needed), which every pass through a loop body would otherwise dispatch: jump offsets (the instructions
  PatchTo wrote) are remapped, a jump to a dropped no-op going to the instruction after it, and the line table
  follows the code. An offset no PatchTo wrote is 0 (the next instruction), which stays right. Dropping no-ops only
  shortens jumps, so every offset still fits C; a function with a jump that did not fit (FarTarget) is laid out by
  LayOutIslands instead. }
procedure CompactNops(T: PFuncTemplate; const Relative: array of Boolean; const FarTarget: array of Integer);
var NewIdx: array of Integer; I, N, Target, C, Steps: Integer; Ins_: QWord;
begin
  if Length(FarTarget) > 0 then
  begin
    LayOutIslands(T, Relative, FarTarget);
    Exit;
  end;
  { each loop below over the code looks at the run's limits every COMPILE_LIMIT_STEPS instructions
    (CheckCompileLimits) }
  Steps := COMPILE_LIMIT_STEPS;
  N := 0;
  for I := 0 to T^.CodeLen - 1 do
  begin
    Dec(Steps);
    if Steps <= 0 then CheckCompileLimits(Steps);
    if InsOp(T^.Code[I]) = opNop then Inc(N);
  end;
  if N = 0 then Exit;
  SetLength(NewIdx, T^.CodeLen + 1);
  N := 0;
  for I := 0 to T^.CodeLen - 1 do
  begin
    Dec(Steps);
    if Steps <= 0 then CheckCompileLimits(Steps);
    NewIdx[I] := N;
    if InsOp(T^.Code[I]) <> opNop then Inc(N);
  end;
  NewIdx[T^.CodeLen] := N;
  for I := 0 to T^.CodeLen - 1 do
  begin
    Dec(Steps);
    if Steps <= 0 then CheckCompileLimits(Steps);
    Ins_ := T^.Code[I];
    if InsOp(Ins_) = opNop then Continue;
    if (I <= High(Relative)) and Relative[I] then
    begin
      Target := I + 1 + InsC(Ins_);
      if Target < 0 then Target := 0;
      if Target > T^.CodeLen then Target := T^.CodeLen;
      C := NewIdx[Target] - (NewIdx[I] + 1);
      Ins_ := (Ins_ and $000000FFFFFFFFFF) or (QWord(C and $FFFFFF) shl 40);
    end;
    T^.Code[NewIdx[I]] := Ins_;
    T^.Lines[NewIdx[I]] := T^.Lines[I];
    if I <= High(T^.Cols) then T^.Cols[NewIdx[I]] := T^.Cols[I];
  end;
  for I := 0 to High(T^.CallSites) do T^.CallSites[I].PC := NewIdx[T^.CallSites[I].PC];
  T^.CodeLen := N;
end;

{ the line and column instructions emitted next are at: N's start (one position lookup for both; a node without a
  position keeps the current one, unless Always, for a statement, which then has line 0 as before) }
procedure TCompiler.NotePosition(N: TGocciaASTNode; Always: Boolean);
var Sp: TGocciaSourceSpan; L, C: Integer;
begin
  Sp := N.Span;
  if Sp.Coordinates = nil then
  begin
    if Always then begin FS.CurLine := 0; FS.CurCol := 0; end;
    Exit;
  end;
  Sp.Coordinates.PositionAtOffset(Sp.StartOffset, L, C);
  if (L > 0) or Always then
  begin
    FS.CurLine := L;
    FS.CurCol := C;
  end;
end;

{ ---------------- coverage: Istanbul's sites (istanbul-lib-instrument's visitor) ---------------- }

function CoverageCoversSource(const SourceName: UnicodeString): Boolean;
begin
  Result := (SourceName <> '') and ((SourceName[1] <> '<') or IsStdinSourceName(SourceName));
end;

function TCompiler.CovOn: Boolean;
begin
  Result := CompileCoverage and not CovMute and not Checking and (TGocciaCoverageTracker.Instance <> nil) and
    TGocciaCoverageTracker.Instance.Enabled and CoverageCoversSource(SourceName);
end;

{ whether what starts at Offset is counted: no `istanbul ignore` comment leaves it out }
function TCompiler.CovOnAt(Offset: Integer): Boolean;
begin
  Result := CovOn and ((CovIgnored = nil) or not CovIgnored.Ignores(Offset));
end;

function TCompiler.CovOnNode(N: TGocciaASTNode): Boolean;
begin
  Result := CovOn and ((CovIgnored = nil) or not CovIgnored.Ignores(CovStartOf(N)));
end;

{ whether the operand N of a conditional or a logical chain has no path in the branch: `istanbul ignore next` }
function TCompiler.CovPathIgnored(N: TGocciaASTNode): Boolean;
begin
  Result := (CovIgnored <> nil) and CovIgnored.HasHint(N, chkNext);
end;

{ a statement counter at Loc: the VM counts it each time execution reaches it }
procedure TCompiler.CovCount(const Loc: TGocciaCoverageLoc; const OrderLine: Integer; const OrderColumn: Integer);
var Idx: Integer; Order: TGocciaCoverageLoc;
begin
  if Loc.StartLine <= 0 then Exit;
  if CovSourceMap <> nil then
  begin
    Order.StartLine := OrderLine;
    Order.StartColumn := OrderColumn;
    Order.EndLine := OrderLine;
    Order.EndColumn := OrderColumn;
    Order := TranslateCoverageLoc(CovSourceMap, Order);
    Idx := TGocciaCoverageTracker.Instance.RegisterStatement(SourceName, TranslateCoverageLoc(CovSourceMap, Loc),
      Order.StartLine, Order.StartColumn);
  end
  else
    Idx := TGocciaCoverageTracker.Instance.RegisterStatement(SourceName, Loc, OrderLine, OrderColumn);
  if Idx <= $7FFFFF then Emit(Ins(opCovStmt, 0, 0, Idx));
end;

procedure TCompiler.CovCountNode(N: TGocciaASTNode);
begin
  if (N <> nil) and CovOn then CovCount(CovLocOf(N), 0, 0);
end;

{ a declarator's initializer (Order, the declarator's pattern when it has one: Istanbul registers the initializer
  on entering the declarator, ahead of whatever the pattern holds). It is the declarator's: a comment that leaves
  out the initializer alone does not leave out its count }
procedure TCompiler.CovCountInitializer(Init, Order: TGocciaASTNode; DeclaratorStart: Integer);
var OrderLoc: TGocciaCoverageLoc;
begin
  if (Init = nil) or not CovOnAt(DeclaratorStart) then Exit;
  OrderLoc.StartLine := 0;
  OrderLoc.StartColumn := 0;
  if (Order <> nil) and (Order.Span.Coordinates <> nil) then OrderLoc := CovLocOf(Order);
  CovCount(CovLocOf(Init), OrderLoc.StartLine, OrderLoc.StartColumn);
end;

{ a class property's value, registered when Istanbul enters the property: at the member's first character }
procedure TCompiler.CovCountFieldValue(Value: TGocciaExpression; MemberStart: Integer);
var OrderLoc: TGocciaCoverageLoc;
begin
  if (Value = nil) or not CovOnNode(Value) then Exit;
  { a field without an initializer has the parser's undefined, spanning a token of the member }
  if (Value is TGocciaLiteralExpression) and (TGocciaLiteralExpression(Value).Kind = lkUndefined) and
     (Value.Span.Text <> 'undefined') then Exit;
  OrderLoc.StartLine := 0;
  OrderLoc.StartColumn := 0;
  if (MemberStart >= 0) and (Value.Span.Coordinates <> nil) then
    OrderLoc := CoverageLocOfOffsets(Value.Span, MemberStart, MemberStart);
  CovCount(CovLocOf(Value), OrderLoc.StartLine, OrderLoc.StartColumn);
end;

{ the statements Istanbul counts: its visitor's list (an expression statement, break, continue, debugger, return,
  throw, try, if, for, for-in, for-of, while, do-while, switch, with, a labeled statement); declarations, blocks
  and the empty statement are not, and a declarator's initializer is (CompileVarDecl) }
procedure TCompiler.CovStatement(S: TGocciaASTNode);
var I, Start: Integer; Sp: TGocciaSourceSpan; Counted: Boolean;
begin
  if not CovOn then Exit;
  Sp := S.Span;
  if Sp.Coordinates = nil then Exit;
  Counted := (S is TGocciaExpressionStatement) or (S is TGocciaBreakStatement) or (S is TGocciaContinueStatement) or
    (S is TGocciaReturnStatement) or (S is TGocciaThrowStatement) or (S is TGocciaTryStatement) or
    (S is TGocciaIfStatement) or (S is TGocciaForStatement) or (S is TGocciaForInStatement) or
    (S is TGocciaForOfStatement) or (S is TGocciaWhileStatement) or (S is TGocciaDoWhileStatement) or
    (S is TGocciaSwitchStatement) or (S is TGocciaWithStatement);
  { the parser reads `debugger;` as an empty statement }
  if (S is TGocciaEmptyStatement) and (Copy(Sp.Text, 1, 8) = 'debugger') then Counted := True;
  { a directive prologue's string is a Directive, not a statement }
  if S is TGocciaExpressionStatement then
    for I := 0 to High(CovDirectives) do
      if CovDirectives[I] = S then Exit;
  { the labels, outermost first: each is a LabeledStatement that runs through its body }
  if S is TGocciaStatement then
    for I := TGocciaStatement(S).LabelCount - 1 downto 0 do
    begin
      Start := TGocciaStatement(S).LabelOffsets[I];
      if CovOnAt(Start) then CovCount(CoverageLocOfOffsets(Sp, Start, Sp.EndOffset), 0, 0);
    end;
  if Counted and CovOnAt(Sp.StartOffset) then CovCount(CoverageLocOfSpan(Sp), 0, 0);
end;

function TCompiler.CovBranch(const BranchType: string; const Loc: TGocciaCoverageLoc;
  const Locs: TGocciaCoverageLocArray): Integer;
var Paths: TGocciaCoverageLocArray; I: Integer;
begin
  if CovSourceMap <> nil then
  begin
    SetLength(Paths, Length(Locs));
    for I := 0 to High(Locs) do Paths[I] := TranslateCoverageLoc(CovSourceMap, Locs[I]);
    Result := TGocciaCoverageTracker.Instance.RegisterBranch(SourceName, BranchType,
      TranslateCoverageLoc(CovSourceMap, Loc), Paths);
  end
  else
    Result := TGocciaCoverageTracker.Instance.RegisterBranch(SourceName, BranchType, Loc, Locs);
  if Result > $7FFFFF then Result := -1;
end;

{ the counter of one path of a registered branch (-1: none registered) }
procedure TCompiler.CovPath(Branch, Path: Integer);
begin
  if (Branch >= 0) and (Path >= 0) and (Path <= $FFFF) then Emit(Ins(opCovBranch, Path, 0, Branch));
end;

{ Istanbul's default-arg branch: the AssignmentPattern, from where its target starts (StartOffset, -1: the default
  value's) to the end of its default value (parentheses around it included), one path at the value }
procedure TCompiler.CovDefaultArg(const Start: TGocciaSourceSpan; StartOffset: Integer; Value: TGocciaExpression);
var Locs: TGocciaCoverageLocArray; Sp: TGocciaSourceSpan; Whole, Closing: TGocciaCoverageLoc;
begin
  if not CovOnNode(Value) then Exit;
  Sp := Value.Span;
  if Sp.Coordinates = nil then Exit;
  if StartOffset < 0 then StartOffset := Start.StartOffset;
  SetLength(Locs, 1);
  Locs[0] := CovLocOf(Value);
  Whole := CoverageLocOfOffsets(Sp, StartOffset, StartOffset);
  Whole.EndLine := Locs[0].EndLine;
  Whole.EndColumn := Locs[0].EndColumn;
  if Value.Parenthesized and Value.HasParenRange then
  begin
    Closing := CoverageLocOfOffsets(Sp, Value.ParenEndOffset, Value.ParenEndOffset);
    Whole.EndLine := Closing.StartLine;
    Whole.EndColumn := Closing.StartColumn;
  end;
  CovPath(CovBranch('default-arg', Whole, Locs), 0);
end;

{ a destructuring default (a = 1 in an object or array pattern): an AssignmentPattern, so a default-arg branch too }
procedure TCompiler.CovPatternDefault(P: TGocciaAssignmentDestructuringPattern);
var Start: Integer;
begin
  Start := P.Span.StartOffset;
  { the target's first token, a `(` around it included (a member target's span starts at its last operator) }
  if (P.Left <> nil) and (P.Left.Span.Coordinates <> nil) then Start := CovStartOf(P.Left);
  if (P.Left <> nil) and P.Left.HasParenRange then Start := Min(Start, P.Left.ParenStartOffset);
  CovDefaultArg(P.Right.Span, Start, P.Right);
end;

{ the next CompileFunction compiles a function of the source: NodeSpan the function node's (StartOffset where the
  node starts, which a class member's decorators and modifiers move before its span), OwnName its own identifier
  (a FunctionDeclaration's or FunctionExpression's, not the name it is given by its binding), '' for none }
procedure TCompiler.CovFunctionNote(const NodeSpan: TGocciaSourceSpan; StartOffset: Integer; const OwnName: string);
begin
  PendingCovOn := False;
  if StartOffset < 0 then StartOffset := NodeSpan.StartOffset;
  if (NodeSpan.Coordinates = nil) or not CovOnAt(StartOffset) then Exit;
  PendingCovOn := True;
  PendingCovName := '';
  PendingCovSpan := NodeSpan;
  PendingCovStart := StartOffset;
  PendingCovIdStart := -1;
  PendingCovIdEnd := -1;
  if OwnName <> '' then
  begin
    PendingCovName := OwnName;
    PendingCovIdStart := CoverageFunctionNameStart(NodeSpan, StartOffset, OwnName);
    { OwnName is the source's own UTF-8: its byte length is the identifier's extent in the source }
    if PendingCovIdStart >= 0 then PendingCovIdEnd := PendingCovIdStart + Length(OwnName);
  end;
end;

{ where V8 locates a failure (a stack trace's frame): the instructions emitted next are at offset Off of Sp's source }
procedure TCompiler.NoteOffset(const Sp: TGocciaSourceSpan; Off: Integer);
var L, C: Integer;
begin
  if (Sp.Coordinates = nil) or (Off < 0) then Exit;
  Sp.Coordinates.PositionAtOffset(Off, L, C);
  if L > 0 then
  begin
    FS.CurLine := L;
    FS.CurCol := C;
  end;
end;

{ a member read is located at its property name, a computed one at its [ }
procedure TCompiler.NoteMemberPosition(M: TGocciaMemberExpression);
var Sp: TGocciaSourceSpan; Src: string; Off: Integer;
begin
  Sp := M.Span;
  if Sp.Coordinates = nil then Exit;
  Src := Sp.Source;
  if M.Computed then
  begin
    if M.PropertyExpression = nil then Exit;
    Off := M.PropertyExpression.Span.StartOffset - 1;
    while (Off >= 0) and (Off < Length(Src)) and (Src[Off + 1] <> '[') do Dec(Off);
  end
  else
  begin
    Off := Sp.EndOffset - Length(M.PropertyName);
    if (Off < 0) or (Copy(Src, Off + 1, Length(M.PropertyName)) <> M.PropertyName) then Exit;
  end;
  NoteOffset(Sp, Off);
end;

{ a call is located at its callee when that is a name, at the property name of a member callee, and otherwise
  (a computed or parenthesized callee, an optional call, a reserved word as the property) at its ( }
procedure TCompiler.NoteCallPosition(Callee: TGocciaExpression; OptionalCall: Boolean);
var Sp: TGocciaSourceSpan; Src: string; Off: Integer; M: TGocciaMemberExpression;
begin
  if not OptionalCall and not Callee.Parenthesized then
  begin
    if Callee is TGocciaIdentifierExpression then begin NotePosition(Callee, False); Exit; end;
    if Callee is TGocciaMemberExpression then
    begin
      M := TGocciaMemberExpression(Callee);
      if not M.Computed and not IsReservedWord(UnicodeString(M.PropertyName)) then
      begin
        NoteMemberPosition(M);
        Exit;
      end;
    end;
  end;
  Sp := Callee.Span;
  if Sp.Coordinates = nil then Exit;
  Src := Sp.Source;
  Off := Sp.EndOffset;
  while (Off < Length(Src)) and (Src[Off + 1] <> '(') do Inc(Off);
  if Off < Length(Src) then NoteOffset(Sp, Off);
end;

{ the call or construct instruction emitted next calls Callee: its source text names it in a TypeError }
procedure TCompiler.RecordCallSite(Callee: TGocciaExpression);
var Text: string; N: Integer;
begin
  Text := CalleeDescriptorFor(Callee).CalleeText;
  if Text = '' then Exit;
  N := Length(FS.Tpl^.CallSites);
  SetLength(FS.Tpl^.CallSites, N + 1);
  FS.Tpl^.CallSites[N].PC := FS.Tpl^.CodeLen;
  FS.Tpl^.CallSites[N].Text := KeptAtom(Text);
end;

procedure TCompiler.PatchHere(PC: Integer);
begin
  PatchTo(PC, FS.Tpl^.CodeLen);
end;

procedure TCompiler.PatchListHere(const L: TJumpList);
var I: Integer;
begin
  for I := 0 to High(L) do PatchHere(L[I]);
end;

procedure AddJump(var L: TJumpList; PC: Integer);
begin
  SetLength(L, Length(L) + 1);
  L[High(L)] := PC;
end;

function TCompiler.Here: Integer;
begin
  Result := FS.Tpl^.CodeLen;
end;

function ConstHash(V: TValue): Cardinal; inline;
begin
  Result := Cardinal(V xor (V shr 29) xor (V shr 47)) * 2654435761;
end;

function TCompiler.AddConst(V: TValue): Integer;
var T: PFuncTemplate; I, Mask, H, Cap: Integer;
begin
  T := FS.Tpl;
  if Length(FS.ConstIndex) = 0 then
  begin
    for I := 0 to FS.NConsts - 1 do
      if T^.Consts[I] = V then Exit(I);
  end
  else
  begin
    Mask := High(FS.ConstIndex);
    H := Integer(ConstHash(V) and Cardinal(Mask));
    while FS.ConstIndex[H] <> 0 do
    begin
      if T^.Consts[FS.ConstIndex[H] - 1] = V then Exit(FS.ConstIndex[H] - 1);
      H := (H + 1) and Mask;
    end;
  end;
  if FS.NConsts > MAX_C_INDEX then
    raise ECompileError.Create('Too many constants in one function: more than 16777216');
  if FS.NConsts >= Length(T^.Consts) then SetLength(T^.Consts, FS.NConsts * 2 + 8);
  Result := FS.NConsts;
  T^.Consts[Result] := V;
  Inc(FS.NConsts);
  if FS.NConsts <= 8 then Exit;
  if FS.NConsts * 2 > Length(FS.ConstIndex) then
  begin
    Cap := 32;
    while Cap < FS.NConsts * 4 do Cap := Cap * 2;
    FS.ConstIndex := nil;
    SetLength(FS.ConstIndex, Cap);
    Mask := Cap - 1;
    for I := 0 to FS.NConsts - 1 do
    begin
      H := Integer(ConstHash(T^.Consts[I]) and Cardinal(Mask));
      while FS.ConstIndex[H] <> 0 do H := (H + 1) and Mask;
      FS.ConstIndex[H] := I + 1;
    end;
    Exit;
  end;
  Mask := High(FS.ConstIndex);
  H := Integer(ConstHash(V) and Cardinal(Mask));
  while FS.ConstIndex[H] <> 0 do H := (H + 1) and Mask;
  FS.ConstIndex[H] := FS.NConsts;
end;

{ a new IC in the current template (its array grows by doubling; FinishFuncArrays trims it) }
function TCompiler.NewICSlot: Integer;
var T: PFuncTemplate;
begin
  T := FS.Tpl;
  if FS.NICs > MAX_C_INDEX then
    raise ECompileError.Create('Too many inline caches in one function: more than 16777216');
  if FS.NICs >= Length(T^.ICs) then SetLength(T^.ICs, FS.NICs * 2 + 8);
  Result := FS.NICs;
  Inc(FS.NICs);
  FillChar(T^.ICs[Result], SizeOf(TPropIC), 0);
  T^.ICs[Result].Slot := -1;
end;

{ S's atom, for a template that is kept. An atom lives as long as the engine and counts towards its memory limit, so a
  compile that is dropped makes none (nil), nor a BigInt constant }
function TCompiler.KeptAtom(const S: UnicodeString): PStr;
begin
  if Checking then Result := nil else Result := AtomOf(S);
end;

{ the slot of the global lexical binding N, -1 without one. No early error rests on it, so a compile that only looks
  for them asks for none }
function TCompiler.GLexIndexOf(const N: UnicodeString): Integer;
begin
  if Checking then Result := -1 else Result := GLexIndex(AtomOf(N));
end;

function TCompiler.AtomConst(const S: UnicodeString): Integer;
begin
  if Checking then Exit(AddConst(MkNumber(0)));
  Result := AddConst(MkPtr(AtomOf(S)));
end;

function TCompiler.CheckedAtomConst(const S: UnicodeString; Limit: Integer): Integer;
begin
  Result := AtomConst(S);
  if Result > Limit then
    raise ECompileError.CreateFmt('Too many constants in one function: more than %d', [Limit + 1]);
end;

function TCompiler.NewIC(const Key: UnicodeString): Integer;
begin
  Result := NewICSlot;
  FS.Tpl^.ICs[Result].Key := KeptAtom(Key);
end;

function TCompiler.SuperIC(const Key: UnicodeString): Integer;
begin
  Result := NewIC(Key);
  if Result > MAX_C_SIGNED_INDEX then
    raise ECompileError.Create('Too many inline caches in one function: more than 8388608');
end;

{ ---------------- registers and scopes ---------------- }

function TCompiler.AllocReg: Integer;
begin
  Result := FS.FreeReg;
  Inc(FS.FreeReg);
  if FS.FreeReg > FS.TempHigh then FS.TempHigh := FS.FreeReg;
  if FS.FreeReg > FS.Tpl^.MaxRegs then FS.Tpl^.MaxRegs := FS.FreeReg;
  if FS.FreeReg >= NO_REG then raise ECompileError.Create('function needs too many registers');
end;

function TCompiler.AllocRegs(N: Integer): Integer;
var I: Integer;
begin
  Result := FS.FreeReg;
  for I := 1 to N do AllocReg;
end;

procedure TCompiler.FreeTo(R: Integer);
begin
  FS.FreeReg := R;
end;

function ProfTplName(T: PFuncTemplate): UnicodeString;
begin
  if T^.Name <> nil then Result := StrToUnicode(T^.Name) else Result := '';
end;

{ the next CompileFunction's function is N (the parser's position of it); Self, for the call }
destructor TCompiler.Destroy;
begin
  FreeAndNil(ModImportIndex);
  FreeAndNil(EvalEnvNames);
  FreeAndNil(EvalSkipLocal);
  FreeAndNil(AnnexBFuncs);
  FreeAndNil(CatchVarTypes);
  inherited Destroy;
end;

function TCompiler.ProfAt(N: TGocciaASTNode): TCompiler;
begin
  Result := Self;
  if (Prof = nil) or (N = nil) then Exit;
  ProfLine := N.Line;
  ProfCol := N.Column;
end;

{ strict-types: the function compiled next declares Annotation as its return type }
function TCompiler.Returning(const Annotation: string): TCompiler;
begin
  Result := Self;
  if ProfileStrictTypes and (Annotation <> '') then
    PendingRetType := StrictCodeOf(ReturnAnnotationToLocalType(Annotation));
end;

{ each function's final name and instruction count, from T down }
procedure TCompiler.ProfNameAll(T: PFuncTemplate);
var I: Integer; Pos: Int64; Name: UnicodeString;
begin
  if (T = nil) or not ProfPositions.TryGetValue(T, Pos) then Exit;
  if T^.TopLevel then Name := '<module>' else Name := ProfTplName(T);
  Prof.NameFunction(ProfName, Integer(Pos shr 32), Integer(Pos and $FFFFFFFF), Name, T^.CodeLen);
  for I := 0 to High(T^.Children) do ProfNameAll(T^.Children[I]);
end;

{ an expression compiled: its node (by kind), the constant-emit attempt every expression makes (a literal is
  loaded as one), and the visit that classifies its kind }
procedure TCompiler.ProfExpr(E: TGocciaExpression);
begin
  { a skipped expression is the undefined that stands for it }
  if E is TGocciaSkippedExpression then Prof.CountNode(TGocciaLiteralExpression)
  else Prof.CountNode(E.ClassType);
  Prof.Count(ccConstantEmitAttempts);
  Prof.Count(ccExpressionTypeVisits);
end;

procedure TCompiler.PushScope(IsTop: Boolean);
var S: TScope;
begin
  S := TScope.Create;
  S.Prof := Prof;
  S.BaseReg := FS.FreeReg;
  S.IsFunctionTop := IsTop;
  if FS.ScopeCount >= Length(FS.Scopes) then SetLength(FS.Scopes, FS.ScopeCount * 2 + 8);
  FS.Scopes[FS.ScopeCount] := S;
  Inc(FS.ScopeCount);
end;

procedure TCompiler.PopScope;
var S: TScope; I: Integer;
begin
  Dec(FS.ScopeCount);
  S := FS.Scopes[FS.ScopeCount];
  if Prof <> nil then Prof.Count(ccLocalListScans, S.Count);
  for I := 0 to S.Count - 1 do
    if S.Bindings[I].Reg < Length(FS.VarRegs) then Dec(FS.VarRegs[S.Bindings[I].Reg]);
  if S.Captured then Emit(Ins(opClose, S.BaseReg, 0, 0));
  FS.FreeReg := S.BaseReg;
  S.Free;
end;

{ 13.1.1 static semantics: await is reserved in an async function's body and parameters (arrows inherit it),
  yield in a generator's (arrows do not inherit it) and, with the other strict-mode reserved words, in strict
  code; for identifier references, binding identifiers and labels alike (escaped spellings reach here decoded) }
{ 12.7.2 ReservedWord (the parser lets an escaped one through as an identifier: 13.1.1 makes it a SyntaxError) }
function IsReservedWord(const N: UnicodeString): Boolean;
begin
  Result := False;
  case Length(N) of
    2: Result := (N = 'do') or (N = 'if') or (N = 'in');
    3: Result := (N = 'for') or (N = 'new') or (N = 'try') or (N = 'var');
    4: Result := (N = 'case') or (N = 'else') or (N = 'enum') or (N = 'null') or (N = 'this') or (N = 'true') or
                 (N = 'void') or (N = 'with');
    5: Result := (N = 'break') or (N = 'catch') or (N = 'class') or (N = 'const') or (N = 'false') or
                 (N = 'super') or (N = 'throw') or (N = 'while');
    6: Result := (N = 'delete') or (N = 'export') or (N = 'import') or (N = 'return') or (N = 'switch') or
                 (N = 'typeof');
    7: Result := (N = 'default') or (N = 'extends') or (N = 'finally');
    8: Result := (N = 'continue') or (N = 'function');   { debugger: the parser makes debugger; an identifier statement }
    10: Result := N = 'instanceof';
  end;
end;

constructor EEarlySyntaxError.CreateAt(const Msg: UnicodeString; LineNo, ColumnNo: Integer);
begin
  inherited Create(Msg);
  Line := LineNo;
  Column := ColumnNo;
end;

procedure RaiseEarlyError(const Msg: UnicodeString; LineNo, ColumnNo: Integer);
begin
  raise EEarlySyntaxError.CreateAt(Msg, LineNo, ColumnNo);
end;

procedure RaiseEarlyError(const Msg: UnicodeString; Node: TGocciaASTNode);
begin
  if Node <> nil then
    raise EEarlySyntaxError.CreateAt(Msg, Node.Line, Node.Column)
  else
    raise EEarlySyntaxError.CreateAt(Msg, 0, 0);
end;

{ 13.2.7.2: a regular expression literal's pattern and flags are early errors. LimitIsError: a limit that the pattern
  meets is one too }
procedure CheckRegExpLiteral(E: TGocciaRegexLiteralExpression; LimitIsError: Boolean); noinline;
var Msg: UnicodeString; Transient: Boolean; Error: EEarlySyntaxError;
begin
  if not Assigned(RegExpValidateHook) then Exit;
  Msg := CallRegExpValidateHook(E.Pattern, E.Flags, LimitIsError, Transient);
  if Msg = '' then Exit;
  Error := EEarlySyntaxError.CreateAt(Msg, E.Line, E.Column);
  Error.Transient := Transient;
  raise Error;
end;

procedure RaiseLimitError(const Msg: UnicodeString; Node: TGocciaASTNode); noinline;
begin
  raise ELimitSyntaxError.CreateAt(Msg, Node.Line, Node.Column);
end;

procedure RaiseOffsetEarlyError(const Msg: UnicodeString; Coords: TGocciaSourceCoordinates;
  Offset: Integer; Fallback: TGocciaASTNode); noinline;
var L, C: Integer;
begin
  if (Coords <> nil) and (Offset > 0) then
  begin
    Coords.PositionAtOffset(Offset, L, C);
    RaiseEarlyError(Msg, L, C);
  end;
  RaiseEarlyError(Msg, Fallback);
end;

procedure RaisePartEarlyError(const Msg: UnicodeString; Coords: TGocciaSourceCoordinates;
  const Key: TGocciaASTPartRange; StartOffset, EndOffset: Integer; Fallback: TGocciaASTNode); noinline;
begin
  if Key.EndOffset > Key.StartOffset then
    RaiseOffsetEarlyError(Msg, Coords, Key.StartOffset, Fallback);
  if EndOffset > StartOffset then
    RaiseOffsetEarlyError(Msg, Coords, StartOffset, Fallback);
  RaiseEarlyError(Msg, Fallback);
end;

procedure RaiseNameEarlyError(const Msg, Name: UnicodeString; Node: TGocciaASTNode); noinline;
var I: Integer; VD: TGocciaVariableDeclaration; UD: TGocciaUsingDeclaration; ED: TGocciaExportDefaultDeclaration;
begin
  if Node <> nil then
  begin
    if Node is TGocciaExportDefaultDeclaration then
    begin
      ED := TGocciaExportDefaultDeclaration(Node);
      if ED.IsDirectDeclaration and (Name = ED.LocalName) and (Name <> GOCCIA_DEFAULT_EXPORT_BINDING) and
         Assigned(ED.Expression) then
        Node := ED.Expression;
    end;
    if Node is TGocciaVariableDeclaration then
    begin
      VD := TGocciaVariableDeclaration(Node);
      for I := 0 to High(VD.Variables) do
        if not VD.Variables[I].IsPattern and (VD.Variables[I].Name = Name) and (VD.Variables[I].NameOffset > 0) then
          RaiseOffsetEarlyError(Msg, VD.Span.Coordinates, VD.Variables[I].NameOffset, Node);
    end
    else if Node is TGocciaUsingDeclaration then
    begin
      UD := TGocciaUsingDeclaration(Node);
      for I := 0 to High(UD.Variables) do
        if not UD.Variables[I].IsPattern and (UD.Variables[I].Name = Name) and (UD.Variables[I].NameOffset > 0) then
          RaiseOffsetEarlyError(Msg, UD.Span.Coordinates, UD.Variables[I].NameOffset, Node);
    end
    else if Node is TGocciaForOfStatement then
      RaiseOffsetEarlyError(Msg, Node.Span.Coordinates, TGocciaForOfStatement(Node).BindingNameOffset, Node)
    else if Node is TGocciaForInStatement then
      RaiseOffsetEarlyError(Msg, Node.Span.Coordinates, TGocciaForInStatement(Node).BindingNameOffset, Node)
    else if Node is TGocciaFunctionDeclaration then
    begin
      if Assigned(TGocciaFunctionDeclaration(Node).FunctionExpression) then
        RaiseOffsetEarlyError(Msg, Node.Span.Coordinates,
          TGocciaFunctionDeclaration(Node).FunctionExpression.NameOffset, Node);
    end
    else if Node is TGocciaFunctionExpression then
      RaiseOffsetEarlyError(Msg, Node.Span.Coordinates, TGocciaFunctionExpression(Node).NameOffset, Node)
    else if Node is TGocciaClassDeclaration then
    begin
      if Assigned(TGocciaClassDeclaration(Node).ClassDefinition) then
        RaiseOffsetEarlyError(Msg, Node.Span.Coordinates,
          TGocciaClassDeclaration(Node).ClassDefinition.NameOffset, Node);
    end
    else if Node is TGocciaClassExpression then
    begin
      if Assigned(TGocciaClassExpression(Node).ClassDefinition) then
        RaiseOffsetEarlyError(Msg, Node.Span.Coordinates,
          TGocciaClassExpression(Node).ClassDefinition.NameOffset, Node);
    end
    else if Node is TGocciaEnumDeclaration then
      RaiseOffsetEarlyError(Msg, Node.Span.Coordinates, TGocciaEnumDeclaration(Node).NameOffset, Node)
    else if Node is TGocciaBindingMatchPattern then
      RaiseOffsetEarlyError(Msg, Node.Span.Coordinates, TGocciaBindingMatchPattern(Node).NameOffset, Node)
    else if Node is TGocciaAsMatchPattern then
      RaiseOffsetEarlyError(Msg, Node.Span.Coordinates, TGocciaAsMatchPattern(Node).NameOffset, Node)
    else if Node is TGocciaImportDeclaration then
      RaiseOffsetEarlyError(Msg, Node.Span.Coordinates, TGocciaImportDeclaration(Node).SpecifierOffset(Name), Node)
    else if Node is TGocciaExportDeclaration then
      RaiseOffsetEarlyError(Msg, Node.Span.Coordinates, TGocciaExportDeclaration(Node).SpecifierOffset(Name), Node)
    else if Node is TGocciaReExportDeclaration then
      RaiseOffsetEarlyError(Msg, Node.Span.Coordinates, TGocciaReExportDeclaration(Node).SpecifierOffset(Name), Node);
    RaiseEarlyError(Msg, Node);
  end;
  RaiseEarlyError(Msg, 0, 0);
end;

procedure RaiseUndefinedExportError(Prog: TGocciaProgram; const LocalName: UnicodeString); noinline;
var I, Offset: Integer; ED: TGocciaExportDeclaration;
begin
  if Prog <> nil then
    for I := 0 to Prog.Body.Count - 1 do
      if Prog.Body[I] is TGocciaExportDeclaration then
      begin
        ED := TGocciaExportDeclaration(Prog.Body[I]);
        Offset := ED.SpecifierOffset(LocalName, True);
        if Offset > 0 then
          RaiseOffsetEarlyError('Export ''' + LocalName + ''' is not defined in module',
            ED.Span.Coordinates, Offset, ED);
      end;
  RaiseEarlyError('Export ''' + LocalName + ''' is not defined in module', 0, 0);
end;

function IdentErrorText(Kind: Integer; const N: UnicodeString): UnicodeString; noinline;
begin
  case Kind of
    1: Result := 'Keyword must not contain escaped characters';
    2: Result := '''arguments'' is not allowed in class field initializer or static initialization block';
    3: Result := 'Unexpected reserved word ''await''';
    4: Result := 'Unexpected reserved word ''yield''';
    6: Result := SErrorNamespaceArguments;
  else
    Result := 'Unexpected strict mode reserved word ''' + N + '''';
  end;
end;

procedure RaiseIdentKind(Kind: Integer; const N: UnicodeString; Node: TGocciaASTNode); noinline;
begin
  RaiseNameEarlyError(IdentErrorText(Kind, N), N, Node);
end;

procedure RaiseIdentKindAt(Kind: Integer; const N: UnicodeString; LineNo, ColNo: Integer); noinline;
begin
  RaiseEarlyError(IdentErrorText(Kind, N), LineNo, ColNo);
end;

{ a label's position is its own, not its statement's, whose span starts after the labels }
procedure RaiseLabelEarlyError(const Msg: UnicodeString; St: TGocciaStatement; Index: Integer); noinline;
var L, C: Integer;
begin
  if St.Span.Coordinates <> nil then
  begin
    St.Span.Coordinates.PositionAtOffset(St.LabelOffsets[Index], L, C);
    RaiseEarlyError(Msg, L, C);
  end;
  RaiseEarlyError(Msg, St);
end;

function AssignTargetNode(E: TGocciaTargetedAssignmentExpression): TGocciaASTNode; inline;
begin
  if Assigned(E.Target) then Result := E.Target else Result := E;
end;

function TCompiler.CheckIdentKind(const N: UnicodeString): Integer;
var F: TFuncState;
begin
  Result := 0;
  if (N = '') or (N[1] = '%') or NoIdentCheck then Exit;
  if (N[1] >= 'b') and (N[1] <= 'w') and IsReservedWord(N) then Exit(1);
  if N = 'arguments' then
  begin
    F := FS;
    while (F <> nil) and F.IsArrow and not F.NoArguments do F := F.Parent;
    if (F <> nil) and F.NoArguments then
    begin
      if F.IsNamespaceBody then Exit(6);
      Exit(2);
    end;
  end;
  if N = 'await' then
  begin
    { an arrow's concise body is [~Await]: only the async function's (or async arrow's) own code }
    F := FS;
    if F.Tpl^.IsAsync or F.IsStaticBlock or F.ParamAwait then Exit(3);
  end
  else if (N = 'yield') and (FS.Tpl^.IsStrict or (FS.Tpl^.IsGenerator and not FS.Tpl^.IsArrow)) then
    Exit(4)
  else if FS.Tpl^.IsStrict and ((N = 'implements') or (N = 'interface') or (N = 'let') or (N = 'package') or
     (N = 'private') or (N = 'protected') or (N = 'public') or (N = 'static')) then
    Exit(5);
end;

procedure TCompiler.CheckIdent(const N: UnicodeString; Node: TGocciaASTNode);
var Kind: Integer;
begin
  Kind := CheckIdentKind(N);
  if Kind <> 0 then RaiseIdentKind(Kind, N, Node);
end;

procedure TCompiler.CheckIdent(const N: UnicodeString; LineNo, ColNo: Integer);
var Kind: Integer;
begin
  Kind := CheckIdentKind(N);
  if Kind <> 0 then RaiseIdentKindAt(Kind, N, LineNo, ColNo);
end;

function TCompiler.DeclareInScopeInternal(S: TScope; const N: UnicodeString; IsConst: Boolean): Integer;
var I: Integer;
begin
  I := S.Find(N);
  if I >= 0 then Exit(S.Bindings[I].Reg);
  { each binding takes a register: GocciaScript's limit, worded as its CLIs word it }
  if FS.FreeReg + 1 >= NO_REG then raise ECompileError.Create('Too many local bindings in one function: more than 65535');
  Result := AllocReg;
  S.Add(N, Result, IsConst);
  if DeclaringLexical then
  begin
    S.Bindings[S.Count - 1].IsLexical := True;
    S.Bindings[S.Count - 1].Initialized := False;
    S.Bindings[S.Count - 1].HoleNop := Emit(Ins(opNop, 0, 0, 0));
  end;
  if Result >= Length(FS.VarRegs) then SetLength(FS.VarRegs, Result * 2 + 16);
  Inc(FS.VarRegs[Result]);
end;

function TCompiler.DeclareInScope(S: TScope; const N: UnicodeString; IsConst: Boolean; Node: TGocciaASTNode): Integer;
begin
  CheckIdent(N, Node);
  Result := DeclareInScopeInternal(S, N, IsConst);
end;

function TCompiler.DeclareInScope(S: TScope; const N: UnicodeString; IsConst: Boolean; LineNo, ColNo: Integer): Integer;
begin
  CheckIdent(N, LineNo, ColNo);
  Result := DeclareInScopeInternal(S, N, IsConst);
end;

function TCompiler.DeclareLocal(const N: UnicodeString; IsConst: Boolean; Node: TGocciaASTNode): Integer;
begin
  Result := DeclareInScope(FS.Scopes[FS.ScopeCount - 1], N, IsConst, Node);
end;

function TCompiler.DeclareLocal(const N: UnicodeString; IsConst: Boolean; LineNo, ColNo: Integer): Integer;
begin
  Result := DeclareInScope(FS.Scopes[FS.ScopeCount - 1], N, IsConst, LineNo, ColNo);
end;

function TCompiler.DeclareLocalInternal(const N: UnicodeString; IsConst: Boolean): Integer;
begin
  Result := DeclareInScopeInternal(FS.Scopes[FS.ScopeCount - 1], N, IsConst);
end;

function TCompiler.ResolveLocal(F: TFuncState; const N: UnicodeString; out Reg: Integer): Boolean;
var I, J: Integer; H: Cardinal;
begin
  H := NameHash(N);
  for I := F.ScopeCount - 1 downto 0 do
  begin
    J := F.Scopes[I].FindH(N, H);
    if J >= 0 then
    begin
      Reg := F.Scopes[I].Bindings[J].Reg;
      Exit(True);
    end;
  end;
  Result := False;
end;

function MarkCaptured(F: TFuncState; Reg: Integer): Boolean;
var I: Integer;
begin
  for I := F.ScopeCount - 1 downto 0 do
    if Reg >= F.Scopes[I].BaseReg then
    begin
      F.Scopes[I].Captured := True;
      Exit(True);
    end;
  Result := False;
end;

{ T keeps the names of F's upvalues, index for index with T^.Upvals (ResolveUpval adds a name and a descriptor
  together) }
procedure KeepUpvalNames(T: PFuncTemplate; F: TFuncState);
var I: Integer;
begin
  if Length(F.UpvalNames) <> Length(T^.Upvals) then
    raise Exception.CreateFmt('internal: %d upvalue names for %d upvalues', [Length(F.UpvalNames), Length(T^.Upvals)]);
  SetLength(T^.UpvalNames, Length(T^.Upvals));
  for I := 0 to High(T^.Upvals) do T^.UpvalNames[I] := AtomOf(F.UpvalNames[I]);
end;

{ upvalue index of N in F (creating descriptors along the chain), -1 if N is global }
{ the module function's cache register of import slot Slot (EmitModuleCaches) }
function ModCacheName(Slot: Integer): UnicodeString;
begin
  Result := '%modcache ' + UnicodeString(IntToStr(Slot));
end;

function TCompiler.ResolveUpval(F: TFuncState; const N: UnicodeString): Integer;
var I, Reg, PIdx: Integer; T: PFuncTemplate;
begin
  if Prof <> nil then Prof.Count(ccUpvalueResolutions);
  I := F.FindUpvalName(N);
  if I >= 0 then Exit(I);
  if F.Parent = nil then Exit(-1);
  T := F.Tpl;
  if ResolveLocal(F.Parent, N, Reg) then
  begin
    if Length(T^.Upvals) >= MAX_UPVALS then
      raise ECompileError.CreateFmt('Too many upvalues in one function: more than %d', [MAX_UPVALS]);
    MarkCaptured(F.Parent, Reg);
    F.AddUpvalName(N);
    SetLength(T^.Upvals, Length(T^.Upvals) + 1);
    T^.Upvals[High(T^.Upvals)].FromParentLocal := True;
    T^.Upvals[High(T^.Upvals)].Index := Reg;
    Exit(High(T^.Upvals));
  end;
  PIdx := ResolveUpval(F.Parent, N);
  if PIdx < 0 then Exit(-1);
  if Length(T^.Upvals) >= MAX_UPVALS then
    raise ECompileError.CreateFmt('Too many upvalues in one function: more than %d', [MAX_UPVALS]);
  F.AddUpvalName(N);
  SetLength(T^.Upvals, Length(T^.Upvals) + 1);
  T^.Upvals[High(T^.Upvals)].FromParentLocal := False;
  T^.Upvals[High(T^.Upvals)].Index := PIdx;
  Result := High(T^.Upvals);
end;

procedure TCompiler.EmitCloseFrom(Depth: Integer);
var I, Base: Integer; Any: Boolean;
begin
  Any := False; Base := 0;
  for I := FS.ScopeCount - 1 downto Depth do
    if FS.Scopes[I].Captured then begin Any := True; Base := FS.Scopes[I].BaseReg; end;
  if Any then Emit(Ins(opClose, Base, 0, 0));
end;

{ a jump out of the scopes from ScopeDepth on and the loops from LoopDepth on. An iteration before may have run code
  that stands after the jump, so when one of these loops makes a closure, a scope around it can be captured although
  its Captured flag does not say so yet: then all these scopes are closed }
procedure TCompiler.EmitCloseLeft(ScopeDepth, LoopDepth: Integer);
var I: Integer;
begin
  for I := LoopDepth to FS.LoopCount - 1 do
  begin
    if (FS.Loops[I].Node <> nil) and (FS.Loops[I].Closures = lcUnknown) then
      if MakesClosure(FS.Loops[I].Node) then FS.Loops[I].Closures := lcSome else FS.Loops[I].Closures := lcNone;
    if FS.Loops[I].Closures = lcSome then
    begin
      if ScopeDepth < FS.ScopeCount then Emit(Ins(opClose, FS.Scopes[ScopeDepth].BaseReg, 0, 0));
      Exit;
    end;
  end;
  EmitCloseFrom(ScopeDepth);
end;

{ ---------------- identifiers ---------------- }

function TCompiler.FindBinding(const N: UnicodeString; out F: TFuncState; out S: TScope; out J: Integer): Boolean;
var I: Integer; H: Cardinal;
begin
  H := NameHash(N);
  F := FS;
  while F <> nil do
  begin
    for I := F.ScopeCount - 1 downto 0 do
    begin
      J := F.Scopes[I].FindH(N, H);
      if J >= 0 then begin S := F.Scopes[I]; Exit(True); end;
    end;
    F := F.Parent;
  end;
  Result := False;
end;

function TCompiler.InTDZ(const N: UnicodeString): Boolean;
var F: TFuncState; S: TScope; J: Integer;
begin
  Result := False;
  if not FindBinding(N, F, S, J) then Exit;
  if not S.Bindings[J].IsLexical then Exit;
  if S.Bindings[J].Initialized and not S.IsSwitch then Exit;
  Result := True;
  { the scope's entry stores the hole (F's code, still being compiled) }
  if S.Bindings[J].HoleNop >= 0 then F.Tpl^.Code[S.Bindings[J].HoleNop] := Ins(opLoadHole, S.Bindings[J].Reg, 0, 0);
end;

function TCompiler.BindingIsConst(const N: UnicodeString): Boolean;
var F: TFuncState; S: TScope; J: Integer;
begin
  Result := FindBinding(N, F, S, J) and S.Bindings[J].IsConst;
end;

{ 9.1.1.1.5 SetMutableBinding of an immutable binding: a TypeError in strict code; a named function expression's
  name (CreateImmutableBinding with strict false) ignores a non-strict assignment }
function TCompiler.EmitConstStore(const N: UnicodeString): Boolean;
var F: TFuncState; S: TScope; J: Integer;
begin
  Result := FindBinding(N, F, S, J) and S.Bindings[J].IsConst;
  if not Result then Exit;
  if S.Bindings[J].IsFnName and not FS.Tpl^.IsStrict then Exit;
  Emit(Ins(opThrowConst, 0, 0, AtomConst(N)));
end;

procedure TCompiler.MarkInitialized(const N: UnicodeString);
var I, J: Integer;
begin
  for I := FS.ScopeCount - 1 downto 0 do
  begin
    J := FS.Scopes[I].Find(N);
    if J >= 0 then
    begin
      if not FS.Scopes[I].IsSwitch then FS.Scopes[I].Bindings[J].Initialized := True;
      Exit;
    end;
  end;
end;

{ 14.11 identifiers in a with statement's body (and the functions in it) whose binding is outside the with:
  each applicable with object is asked first, innermost first (Idx gets their positions in WithNames) }
function TCompiler.WithsFor(const N: UnicodeString; var Idx: array of Integer): Integer;
var F, G: TFuncState; S, I: Integer; Found: Boolean; Inside: Boolean;
begin
  Result := 0;
  if (WithCount = 0) or (N = '') or (N[1] = '%') or (N[1] = '#') then Exit;
  { where the static binding is: function F, scope S (F nil: none, a global) }
  F := FS; S := -1; Found := False;
  while (F <> nil) and not Found do
  begin
    for S := F.ScopeCount - 1 downto 0 do
      if F.Scopes[S].Find(N) >= 0 then begin Found := True; Break; end;
    if not Found then F := F.Parent;
  end;
  for I := WithCount - 1 downto 0 do
  begin
    { a namespace body's entry is for the names the namespace exports }
    if (WithKinds[I] = 5) and ((WithExports[I] = nil) or (WithExports[I].IndexOf(N) < 0)) then Continue;
    Inside := False;
    if Found then
    begin
      if (F = WithFuncs[I]) and (WithKinds[I] = 2) then
      begin
        Inside := EvalDepth[F.Scopes[S].Bindings[F.Scopes[S].Find(N)].Reg] <= WithDepths[I];
        { a parameter under its function's body environment: that environment is asked first }
        if Inside and (Copy(WithNames[I], 1, 9) = '%evalenvb') and
           ((EvalFlags[F.Scopes[S].Bindings[F.Scopes[S].Find(N)].Reg] and efParamBinding) <> 0) and
           (EvalDepth[F.Scopes[S].Bindings[F.Scopes[S].Find(N)].Reg] = WithDepths[I]) then
          Inside := False;
      end
      else if (F = WithFuncs[I]) and (WithKinds[I] = 4) then
        { the body's variable environment: inside it every binding of the function but its parameters }
        Inside := not F.Scopes[S].Bindings[F.Scopes[S].Find(N)].IsParam
      else if (F = WithFuncs[I]) and (WithKinds[I] = 3) then
        { a with statement around the direct eval: the caller's bindings come innermost first, so one listed
          before the with's object is inside its body }
        Inside := F.Scopes[S].Find(N) < WithScopes[I]
      else if F = WithFuncs[I] then Inside := S >= WithScopes[I]
      else
      begin
        { a function nested in the with's function, compiled now, is inside the with's body }
        G := F.Parent;
        while (G <> nil) and (G <> WithFuncs[I]) do G := G.Parent;
        Inside := G <> nil;
      end;
    end;
    if Inside then Break;   { an inner declaration shadows this with and every outer one }
    if Result > High(Idx) then
      raise ELimitSyntaxError.CreateAt(Format(SErrorBytecodeWithLimit, [High(Idx) + 1]), FS.CurLine, FS.CurCol);
    Idx[Result] := I;
    Inc(Result);
    { a namespace's entry reads its object's property unconditionally: no outer entry is reached }
    if WithKinds[I] = 5 then Break;
  end;
end;

{ for each applicable with object: if it has the binding, Dest := its value (ThisReg >= 0: the object), then jump
  to the end; the static lookup follows the chain }
procedure TCompiler.EmitWithChain(const N: UnicodeString; Dest, ThisReg: Integer; var Ends: TJumpList; ForCall: Boolean);
var Idx: array[0..63] of Integer; C, I, T, J: Integer;
begin
  SetLength(Ends, 0);
  C := WithsFor(N, Idx);
  for I := 0 to C - 1 do
  begin
    T := AllocRegs(2);
    LoadIdentInternal(WithNames[Idx[I]], T);
    if WithKinds[Idx[I]] = 5 then
    begin
      { a namespace's export: its object's property, as TypeScript's emit reads N.x (this the object for a call) }
      Emit(Ins(opGetProp, Dest, T, NewIC(N)));
      if ThisReg >= 0 then Emit(Ins(opMov, ThisReg, T, 0));
      SetLength(Ends, Length(Ends) + 1);
      Ends[High(Ends)] := EmitJ(opJmp, 0, 0);
      FreeTo(T);
      Break;
    end;
    Emit(Ins(opWithHas, T + 1, T, AtomConst(N)));
    J := EmitJ(opJF, T + 1, 0);
    Emit(Ins(opWithGet, Dest, T, CheckedAtomConst(N, MAX_C_SIGNED_INDEX)) or (QWord(Ord(FS.Tpl^.IsStrict)) shl 63));
    { ThisReg: the reference's environment; a call's this, where an eval's variable environment (declarative)
      gives undefined }
    if ThisReg >= 0 then
    begin
      if ForCall and (WithKinds[Idx[I]] in [1, 2, 4]) then Emit(Ins(opLoadUndef, ThisReg, 0, 0))
      else Emit(Ins(opMov, ThisReg, T, 0));
    end;
    SetLength(Ends, Length(Ends) + 1);
    Ends[High(Ends)] := EmitJ(opJmp, 0, 0);
    PatchHere(J);
    FreeTo(T);
  end;
end;

procedure TCompiler.LoadIdent(const N: UnicodeString; Dest: Integer; Node: TGocciaASTNode);
var Ends: TJumpList; I: Integer;
begin
  CheckIdent(N, Node);
  if WithCount = 0 then begin LoadIdentStatic(N, Dest, Node); Exit; end;
  EmitWithChain(N, Dest, -1, Ends);
  LoadIdentStatic(N, Dest, Node);
  for I := 0 to High(Ends) do PatchHere(Ends[I]);
end;

{ a reference LoadIdentThis resolved, its with object (or undefined) in Env }
function WithRef(Env: Integer): TNameRef;
begin
  Result.Env := Env;
  Result.Found := -1;
  Result.IC := -1;
end;

{ PutValue to a reference ResolveName or LoadIdentThis resolved before the value ran. Resolved: LoadIdentThis's, whose
  read found the static binding }
procedure TCompiler.StoreIdentRef(const N: UnicodeString; const Rf: TNameRef; Src: Integer; Resolved: Boolean = False);
var J, J2, T, C: Integer; Idx: array[0..63] of Integer;
begin
  if Rf.Env < 0 then begin StoreRefStatic(N, Rf, Src, Resolved); Exit; end;
  C := WithsFor(N, Idx);
  if (C > 0) and (WithKinds[Idx[0]] = 5) then
  begin
    { a namespace's export: Env is its object }
    if not NsInitializing and (WithConsts[Idx[0]] <> nil) and (WithConsts[Idx[0]].IndexOf(N) >= 0) then
      Emit(Ins(opThrowConst, 0, 0, AtomConst(N)))
    else
      Emit(Ins(opSetProp, Rf.Env, Src, NewIC(N)));
    Exit;
  end;
  { a namespace's exported const behind a with statement in its body: Env is the namespace's object when no with
    object held N }
  for J := 0 to C - 1 do
    if (WithKinds[Idx[J]] = 5) and not NsInitializing and (WithConsts[Idx[J]] <> nil) and
       (WithConsts[Idx[J]].IndexOf(N) >= 0) then
    begin
      T := AllocReg;
      LoadIdentInternal(WithNames[Idx[J]], T);
      Emit(Ins(opSEq, T, T, Rf.Env));
      J2 := EmitJ(opJF, T, 0);
      Emit(Ins(opThrowConst, 0, 0, AtomConst(N)));
      PatchHere(J2);
      FreeTo(T);
      Break;
    end;
  J := EmitJ(opJUndef, Rf.Env, 0);
  { 9.1.1.2.5 SetMutableBinding of an object environment }
  Emit(Ins(opWithSet, Rf.Env, Src, CheckedAtomConst(N, MAX_WITH_SET_CONST)) or (QWord(2 + Ord(FS.Tpl^.IsStrict)) shl 62));
  J2 := EmitJ(opJmp, 0, 0);
  PatchHere(J);
  StoreRefStatic(N, Rf, Src, Resolved);
  PatchHere(J2);
end;

procedure TCompiler.StoreRefStatic(const N: UnicodeString; const Rf: TNameRef; Src: Integer; Resolved: Boolean);
begin
  if Rf.Found < 0 then begin StoreIdentStatic(N, Src, False, Resolved); Exit; end;
  NoteWrite(N);
  Emit(Ins(opSetGlobalRef, Src, Rf.Found, Rf.IC));
end;

{ whether an assignment to N of a value that runs code has to resolve N before the value: where a with object can hold
  N, or N is the global environment's. Any other binding is known when the code is compiled }
function TCompiler.NeedsResolve(const N: UnicodeString): Boolean;
begin
  Result := (WithsFor(N, WithIdxScratch) > 0) or IsGlobalRef(N);
end;

{ ResolveBinding(N) (9.4.2) for StoreIdentRef, in registers of its own }
procedure TCompiler.ResolveName(const N: UnicodeString; Node: TGocciaASTNode; out Rf: TNameRef);
var Idx: array[0..63] of Integer; C, I, T, J: Integer; Ends: TJumpList; Namespace: Boolean;
begin
  CheckIdent(N, Node);
  SetLength(Ends, 0);
  C := WithsFor(N, Idx);
  Namespace := False;
  for I := 0 to C - 1 do Namespace := Namespace or (WithKinds[Idx[I]] = 5);
  Rf := WithRef(-1);
  if C > 0 then Rf.Env := AllocReg;
  { (a namespace's export is always there, so its name goes no further out) }
  if not Namespace and IsGlobalRef(N) then
  begin
    Rf.Found := AllocReg;
    Rf.IC := NewIC(N);
  end;
  for I := 0 to C - 1 do
  begin
    T := AllocRegs(2);
    LoadIdentInternal(WithNames[Idx[I]], T);
    if WithKinds[Idx[I]] = 5 then
    begin
      Emit(Ins(opMov, Rf.Env, T, 0));
      SetLength(Ends, Length(Ends) + 1);
      Ends[High(Ends)] := EmitJ(opJmp, 0, 0);
      FreeTo(T);
      Break;
    end;
    Emit(Ins(opWithHas, T + 1, T, AtomConst(N)));
    J := EmitJ(opJF, T + 1, 0);
    Emit(Ins(opMov, Rf.Env, T, 0));
    SetLength(Ends, Length(Ends) + 1);
    Ends[High(Ends)] := EmitJ(opJmp, 0, 0);
    PatchHere(J);
    FreeTo(T);
  end;
  if C > 0 then Emit(Ins(opLoadUndef, Rf.Env, 0, 0));
  if Rf.Found >= 0 then Emit(Ins(opHasGlobalRef, Rf.Found, 0, Rf.IC));
  for I := 0 to High(Ends) do PatchHere(Ends[I]);
end;

{ a call's callee by name: this is the with object it came from, else undefined }
procedure TCompiler.LoadIdentThis(const N: UnicodeString; Dest, ThisReg: Integer; ForCall: Boolean;
  Node: TGocciaASTNode);
var Ends: TJumpList; I: Integer;
begin
  CheckIdent(N, Node);
  EmitWithChain(N, Dest, ThisReg, Ends, ForCall);
  LoadIdentStatic(N, Dest, Node);
  Emit(Ins(opLoadUndef, ThisReg, 0, 0));
  for I := 0 to High(Ends) do PatchHere(Ends[I]);
end;

{ N, resolved to register Reg, is a parameter whose initialization has not come yet (parameter initializers are
  compiling: 10.2.11 FunctionDeclarationInstantiation with parameter expressions) }
function TCompiler.ParamInTDZ(const N: UnicodeString; Reg: Integer): Boolean;
var J: Integer;
begin
  Result := False;
  if (FS.ParamTDZ = nil) or (FS.ParamTDZ.IndexOf(N) < 0) then Exit;
  J := FS.Scopes[0].Find(N);
  Result := (J >= 0) and (FS.Scopes[0].Bindings[J].Reg = Reg);
end;

procedure TCompiler.LoadIdentInternal(const N: UnicodeString; Dest: Integer);
begin
  LoadIdentStatic(N, Dest, nil);
end;

{ N's value into register Dest; a read that throws leaves a variable's own register (y = later) as it was }
procedure TCompiler.LoadIdentStatic(const N: UnicodeString; Dest: Integer; Node: TGocciaASTNode);
var Reg, U, T: Integer; F: TFuncState;

  { whether N is the arguments object that --compat-arguments-object would make: the name inside a function that is no
    arrow function. A name that no binding takes is then the global of a host or a ReferenceError, which says so }
  function MissesArgumentsObject: Boolean;
  begin
    if (N <> 'arguments') or ProfileArgumentsObject then Exit(False);
    F := FS;
    while (F <> nil) and F.IsArrow do F := F.Parent;
    Result := (F <> nil) and (F.Parent <> nil);
  end;

begin
  if ResolveLocal(FS, N, Reg) then
  begin
    if ParamInTDZ(N, Reg) then
    begin
      { a parameter read before its own initialization: a ReferenceError }
      T := AllocReg;
      Emit(Ins(opLoadHole, T, 0, 0));
      Emit(Ins(opCheckHole, T, 0, AtomConst(N)));
      FreeTo(T);
      Exit;
    end;
    if InTDZ(N) then Emit(Ins(opCheckHole, Reg, 0, AtomConst(N)));
    if Reg <> Dest then Emit(Ins(opMov, Dest, Reg, 0));
    Exit;
  end;
  if (N <> 'arguments') or not ImplicitArgumentsFirst then
  begin
    U := ResolveUpval(FS, N);
    if U >= 0 then
    begin
      T := Dest;
      if InTDZ(N) and IsVarReg(Dest) then T := AllocReg;
      Emit(InsWithUpv(opGetUpv, T, U));
      if InTDZ(N) then Emit(Ins(opCheckHole, T, 0, AtomConst(N)));
      if T <> Dest then
      begin
        Emit(Ins(opMov, Dest, T, 0));
        FreeTo(T);
      end;
      Exit;
    end;
  end;
  if ModImportsVisible and (ModImportSlot(N) >= 0) then begin EmitModGet(ModImportSlot(N), Dest); Exit; end;
  if (N = 'arguments') and ProfileArgumentsObject then
  begin
    F := FS;
    while (F <> nil) and F.IsArrow do F := F.Parent;
    { goal 4: eval code (an arrow) uses its caller's arguments object }
    if (F <> nil) and F.IsEvalOuter then
    begin
      U := ResolveUpval(FS, '%arguments');
      if U >= 0 then begin Emit(InsWithUpv(opGetUpv, Dest, U)); Exit; end;
    end;
    { a Script's or global eval code's top level has no arguments binding; isolated code (goal 0, including a
      direct eval inside a function until the engine gives it its caller's scope) keeps an arguments object of its own }
    if (F <> nil) and ((F.Parent <> nil) or (Goal = 0)) then
    begin
      F.ArgsUsed := True;
      if not SafeArgsUse then F.ArgsEscaped := True;
      if F = FS then Emit(Ins(opMov, Dest, F.ArgsReg, 0))
      else Emit(InsWithUpv(opGetUpv, Dest, ResolveUpval(FS, '%arguments')));
      Exit;
    end;
  end;
  { 15.7.1 AllPrivateIdentifiersValid: a private name no enclosing class declares (eval code has no scope here) }
  if (N <> '') and (N[1] = '#') and (Goal <> 2) then
    RaiseEarlyError('Private field ''' + N + ''' must be declared in an enclosing class', Node);
  if N = 'undefined' then begin Emit(Ins(opLoadUndef, Dest, 0, 0)); Exit; end;
  if N = 'NaN' then begin LoadNumber(NaN, Dest); Exit; end;
  if N = 'Infinity' then begin LoadNumber(Infinity, Dest); Exit; end;
  U := GLexIndexOf(N);
  if (U >= 0) and (U <= MAX_C_INDEX) then begin Emit(Ins(opGetGLex, Dest, 0, U)); Exit; end;
  Emit(Ins(opGetGlobal, Dest, Ord(MissesArgumentsObject), NewIC(N)));
end;

procedure TCompiler.StoreIdent(const N: UnicodeString; Src: Integer; IsInit: Boolean; Node: TGocciaASTNode;
  Resolved: Boolean = False);
var Idx: array[0..63] of Integer; C, I, T, J: Integer; Ends: TJumpList;
begin
  CheckIdent(N, Node);
  if WithCount = 0 then begin StoreIdentStatic(N, Src, IsInit, Resolved); Exit; end;
  C := WithsFor(N, Idx);
  SetLength(Ends, 0);
  for I := 0 to C - 1 do
  begin
    T := AllocRegs(2);
    LoadIdentInternal(WithNames[Idx[I]], T);
    if WithKinds[Idx[I]] = 5 then
    begin
      { a namespace's export: its object's property (an exported const only at its initialization) }
      if not IsInit and not NsInitializing and (WithConsts[Idx[I]] <> nil) and
         (WithConsts[Idx[I]].IndexOf(N) >= 0) then
        Emit(Ins(opThrowConst, 0, 0, AtomConst(N)))
      else
        Emit(Ins(opSetProp, T, Src, NewIC(N)));
      SetLength(Ends, Length(Ends) + 1);
      Ends[High(Ends)] := EmitJ(opJmp, 0, 0);
      FreeTo(T);
      Break;
    end;
    Emit(Ins(opWithHas, T + 1, T, AtomConst(N)));
    J := EmitJ(opJF, T + 1, 0);
    Emit(Ins(opWithSet, T, Src, CheckedAtomConst(N, MAX_WITH_SET_CONST)) or (QWord(2 + Ord(FS.Tpl^.IsStrict)) shl 62));
    SetLength(Ends, Length(Ends) + 1);
    Ends[High(Ends)] := EmitJ(opJmp, 0, 0);
    PatchHere(J);
    FreeTo(T);
  end;
  StoreIdentStatic(N, Src, IsInit, Resolved);
  for I := 0 to High(Ends) do PatchHere(Ends[I]);
end;

procedure TCompiler.PushWithEntry(const Nm: UnicodeString; F: TFuncState; Scope, Kind, Depth: Integer);
begin
  if WithCount >= Length(WithNames) then
  begin
    SetLength(WithNames, WithCount * 2 + 4); SetLength(WithFuncs, WithCount * 2 + 4); SetLength(WithScopes, WithCount * 2 + 4);
    SetLength(WithKinds, WithCount * 2 + 4); SetLength(WithDepths, WithCount * 2 + 4);
    SetLength(WithExports, WithCount * 2 + 4); SetLength(WithConsts, WithCount * 2 + 4);
  end;
  WithExports[WithCount] := nil; WithConsts[WithCount] := nil;
  WithNames[WithCount] := Nm; WithFuncs[WithCount] := F; WithScopes[WithCount] := Scope;
  WithKinds[WithCount] := Kind; WithDepths[WithCount] := Depth;
  Inc(WithCount);
end;

{ 14.11.2 with (Object) Statement: ToObject, an object environment for the body (a hidden local, captured by the
  body's functions like any other) }
procedure TCompiler.CompileWith(S: TGocciaWithStatement);
var R: Integer; Nm: UnicodeString;
begin
  if FS.Tpl^.IsStrict then RaiseEarlyError('Strict mode code may not include a with statement', S);
  CheckStatementBody(S.Body, False, False);
  PushScope;
  Nm := '%with' + IntToStr(WithSerial);
  Inc(WithSerial);
  R := DeclareLocalInternal(Nm, True);
  ExprTo(S.ObjectExpression, R);
  Emit(Ins(opWithObj, R, 0, 0));
  PushWithEntry(Nm, FS, FS.ScopeCount, 0, 0);
  try
    Stmt(S.Body);
  finally
    Dec(WithCount);
  end;
  PopScope;
end;

function TCompiler.IsGlobalRef(const N: UnicodeString): Boolean;
var R: Integer;
begin
  Result := not ResolveLocal(FS, N, R) and (ResolveUpval(FS, N) < 0) and not (ModImportsVisible and (ModImportSlot(N) >= 0)) and
    not ((N = 'arguments') and ArgumentsBound) and (GLexIndexOf(N) < 0);
end;

procedure TCompiler.StoreIdentStatic(const N: UnicodeString; Src: Integer; IsInit: Boolean; Resolved: Boolean = False);
var Reg, U, T: Integer; F: TFuncState;
begin
  NoteWrite(N);
  if ResolveLocal(FS, N, Reg) then
  begin
    if not IsInit and ParamInTDZ(N, Reg) then
    begin
      { an assignment to a parameter before its own initialization: a ReferenceError }
      T := AllocReg;
      Emit(Ins(opLoadHole, T, 0, 0));
      Emit(Ins(opCheckHole, T, 0, AtomConst(N)));
      FreeTo(T);
      Exit;
    end;
    if not IsInit then
    begin
      if InTDZ(N) then Emit(Ins(opCheckHole, Reg, 0, AtomConst(N)));
      if EmitConstStore(N) then Exit;
    end;
    T := BindingType(N);
    if T <> 0 then Emit(Ins(opCheckType, Src, 0, T));
    if Reg <> Src then Emit(Ins(opMov, Reg, Src, 0));
    Exit;
  end;
  { as LoadIdentStatic: a function's own arguments binding shadows an outer one (a global let arguments) }
  if (N = 'arguments') and ImplicitArgumentsFirst then U := -1
  else U := ResolveUpval(FS, N);
  if U >= 0 then
  begin
    if not IsInit then
    begin
      if InTDZ(N) then
      begin
        T := AllocReg;
        Emit(InsWithUpv(opGetUpv, T, U));
        Emit(Ins(opCheckHole, T, 0, AtomConst(N)));
        FreeTo(T);
      end;
      if EmitConstStore(N) then Exit;
    end;
    T := BindingType(N);
    if T <> 0 then Emit(Ins(opCheckType, Src, 0, T));
    Emit(InsWithUpv(opSetUpv, Src, U));
    Exit;
  end;
  if ModImportsVisible and (ModImportSlot(N) >= 0) then
  begin
    { an import binding is immutable (9.1.1.5.5 CreateImportBinding): a ReferenceError while its target is
      uninitialized, otherwise a TypeError (module code is strict) }
    T := AllocReg;
    EmitModGet(ModImportSlot(N), T);
    FreeTo(T);
    Emit(Ins(opThrowConst, 0, 0, AtomConst(N)));
    Exit;
  end;
  if (N = 'arguments') and ProfileArgumentsObject then
  begin
    { a non-strict function's arguments binding is mutable (10.2.11 step 22.f: CreateMutableBinding), as
      LoadIdentStatic resolves it }
    F := FS;
    while (F <> nil) and F.IsArrow do F := F.Parent;
    if (F <> nil) and F.IsEvalOuter then
    begin
      U := ResolveUpval(FS, '%arguments');
      if U >= 0 then begin Emit(InsWithUpv(opSetUpv, Src, U)); Exit; end;
    end;
    if (F <> nil) and ((F.Parent <> nil) or (Goal = 0)) then
    begin
      F.ArgsUsed := True;
      F.ArgsEscaped := True;
      if F = FS then begin if F.ArgsReg <> Src then Emit(Ins(opMov, F.ArgsReg, Src, 0)); end
      else Emit(InsWithUpv(opSetUpv, Src, ResolveUpval(FS, '%arguments')));
      Exit;
    end;
  end;
  U := GLexIndexOf(N);
  if (U >= 0) and (U <= MAX_C_INDEX) then begin Emit(Ins(opSetGLex, Src, 0, U)); Exit; end;
  Emit(Ins(opSetGlobal, Src, Ord(Resolved), NewIC(N)));
end;

{ an early error; at the top level of eval code (or a ShadowRealm's evaluate) it says "What is not allowed in
  this eval context", as GocciaScript does. F: the function the construct is in (nil: the top level was reached) }
procedure TCompiler.RaiseEvalAware(const Msg, What: UnicodeString; Node: TGocciaASTNode; F: TFuncState);
begin
  if F <> nil then
  begin
    while (F <> nil) and F.IsArrow do F := F.Parent;
    if (F <> nil) and (F.Parent <> nil) and not F.IsEvalOuter then RaiseEarlyError(Msg, Node);
  end;
  if EvalContext then RaiseEarlyError(What + ' is not allowed in this eval context', Node);
  RaiseEarlyError(Msg, Node);
end;

function TCompiler.HomeRegister(SuperNode: TGocciaASTNode): Integer;
var F: TFuncState;
begin
  { the nearest non-arrow function holds its home object in a reserved register; the program's top level (eval
    code outside a method: 19.2.1.1) has none }
  F := FS;
  while (F <> nil) and F.IsArrow do F := F.Parent;
  { goal 4: eval code in a method reaches its caller's home object }
  if (F <> nil) and F.IsEvalOuter then
  begin
    if F.Scopes[0].Find('%home') < 0 then RaiseEvalAware('''super'' keyword unexpected here', 'super property access', SuperNode);
    Exit(-1);
  end;
  if (F = nil) or (F.Parent = nil) then RaiseEvalAware('''super'' keyword unexpected here', 'super property access', SuperNode);
  if not FS.IsArrow then
  begin
    FS.HomeUsed := True;
    Exit(FS.HomeReg);
  end;
  F := FS;
  while (F <> nil) and F.IsArrow do F := F.Parent;
  if F = nil then raise ECompileError.Create('super outside a method');
  F.HomeUsed := True;
  Result := -1;
end;

function TCompiler.NewTargetRegister: Integer;
begin
  { an async function or a generator is never constructed: its new.target is undefined (and its async machinery
    reuses the register) }
  if not FS.IsArrow and (FS.Tpl^.IsAsync or FS.Tpl^.IsGenerator) then Exit(-1);
  if not FS.IsArrow then
  begin
    FS.NewTargetUsed := True;
    Exit(FS.NewTargetReg);
  end;
  Result := -1;
end;

{ an arrow's new.target: its nearest non-arrow function's, which must then fill its register }
function TCompiler.NewTargetFromArrow: Boolean;
var F: TFuncState;
begin
  F := FS;
  while (F <> nil) and F.IsArrow do F := F.Parent;
  if (F <> nil) and not F.IsEvalOuter and (F.Tpl^.IsAsync or F.Tpl^.IsGenerator) then Exit(False);
  if (F <> nil) and not F.IsEvalOuter then F.NewTargetUsed := True;
  Result := ResolveUpval(FS, '%newtarget') >= 0;
end;

{ new.target outside every non-arrow function: a SyntaxError (15.1.1 / 19.2.1.1), except in eval code whose caller
  is one (goal 4: its new.target an upvalue) }
function TCompiler.NewTargetOutside: Boolean;
var F: TFuncState;
begin
  F := FS;
  while (F <> nil) and F.IsArrow do F := F.Parent;
  Result := (F = nil) or ((F.Parent = nil) and not F.IsEvalOuter) or (F.IsEvalOuter and F.NoNewTarget);
end;

{ ---------------- literals ---------------- }

procedure TCompiler.LoadNumber(D: Double; Dest: Integer);
var V: TValue;
begin
  V := MkNumber(D);
  if IsInt(V) and (IntOf(V) >= -8000000) and (IntOf(V) <= 8000000) then
    Emit(Ins(opLoadI, Dest, 0, IntOf(V)))
  else
    Emit(Ins(opLoadK, Dest, 0, AddConst(V)));
end;

procedure TCompiler.LoadString(const S: UnicodeString; Dest: Integer);
begin
  Emit(Ins(opLoadK, Dest, 0, AtomConst(S)));
end;

procedure TCompiler.CompileLiteral(L: TGocciaLiteralExpression; Dest: Integer);
var Save: Integer;
begin
  if Checking and (L is TGocciaSkippedExpression) then
  begin
    Save := FS.FreeReg;
    ExprAny(TGocciaSkippedExpression(L).Skipped);
    FreeTo(Save);
  end;
  case L.Kind of
    lkNumber: LoadNumber(L.NumberValue, Dest);
    lkString: LoadString(UnicodeString(L.StringValue), Dest);
    lkBoolean: if L.BooleanValue then Emit(Ins(opLoadTrue, Dest, 0, 0)) else Emit(Ins(opLoadFalse, Dest, 0, 0));
    lkNull: Emit(Ins(opLoadNull, Dest, 0, 0));
    lkUndefined: Emit(Ins(opLoadUndef, Dest, 0, 0));
    lkBigInt:
      if Checking then Emit(Ins(opLoadK, Dest, 0, AddConst(MkNumber(0))))
      else Emit(Ins(opLoadK, Dest, 0, AddConst(BigToValue(L.BigIntValue, True))));
  end;
end;

{ ---------------- functions ---------------- }

function TCompiler.ChildIndex(T: PFuncTemplate): Integer;
var P: PFuncTemplate;
begin
  P := FS.Tpl;
  if Length(P^.Children) > MAX_C_INDEX then
    raise ECompileError.Create('Too many nested functions in one function: more than 16777216');
  SetLength(P^.Children, Length(P^.Children) + 1);
  P^.Children[High(P^.Children)] := T;
  Result := High(P^.Children);
end;

procedure TCompiler.EmitClosure(Dest: Integer; T: PFuncTemplate);
begin
  Emit(Ins(opClosure, Dest, 0, ChildIndex(T)));
end;

function BodyStatements(Body: TGocciaASTNode): TObjectList<TGocciaASTNode>;
begin
  if Body is TGocciaBlockStatement then Result := TGocciaBlockStatement(Body).Nodes else Result := nil;
end;

{ a lazy stub (Goccia.Lazy): the names its function uses that the enclosing code binds become its upvalues now, as they
  would when compiling it here; per name what its binding is (const, a TDZ check needed, a function expression's
  own name), for the stand-in of the compile on its first call }
procedure TCompiler.MakeLazyStub(T: PFuncTemplate; const Name: UnicodeString; Id: Integer; IsArrow, IsGenerator,
  IsAsync, IsMethod, IsClassCtor, IsDerived, ObjMeth, NoArgs, StaticBlk: Boolean);
var Src: TLazySource; R: ^TLazyRec; Stub: PLazyStub; I, J, Fl: Integer; BF: TFuncState; S: TScope;
begin
  Src := CurLazySource;
  R := @Src.Recs[Id];
  if ffStrict in R^.Flags then T^.IsStrict := True;
  { a method using super needs its home object, which the code defining it sets when HomeReg says so
    (LastChildUsesHome); the compiled template's own value replaces this }
  if (IsMethod or ObjMeth) and (ffSuperProp in R^.Flags) then T^.HomeReg := 0;
  for I := 0 to High(R^.Free) do
    { a module's import: read through the module's cell table and the import's cache register (EmitModGet) }
    if (ResolveUpval(FS, R^.Free[I]) < 0) and ModImportsVisible and (ModImportSlot(R^.Free[I]) >= 0) then
    begin
      ResolveUpval(FS, ModCacheName(ModImportSlot(R^.Free[I])));
      ResolveUpval(FS, '%modcells');
    end;
  if ModImportsVisible and not Src.HaveImports and (ModImportNames <> nil) then
  begin
    SetLength(Src.ModImports, ModImportNames.Count);
    for I := 0 to ModImportNames.Count - 1 do Src.ModImports[I] := ModImportNames[I];
    Src.HaveImports := True;
  end;
  if IsArrow and (ffUsesThis in R^.Flags) then ResolveUpval(FS, '%this');
  { a named function expression calls itself by its name, bound around it (CompileFuncExpr) }
  if (ffExpression in R^.Flags) and (R^.Name <> '') then ResolveUpval(FS, R^.Name);
  New(Stub);
  Stub^.Failed := False;
  Stub^.Src := Src;
  Stub^.Id := Id;
  Stub^.CompileName := Name;
  Stub^.IsArrow := IsArrow;
  Stub^.IsGenerator := IsGenerator;
  Stub^.IsAsync := IsAsync;
  Stub^.IsStrict := T^.IsStrict;
  Stub^.IsMethod := IsMethod;
  Stub^.IsClassCtor := IsClassCtor;
  Stub^.IsDerived := IsDerived;
  Stub^.ObjLiteralMethod := ObjMeth;
  Stub^.NoArguments := NoArgs;
  Stub^.StaticBlock := StaticBlk;
  Stub^.InDerivedCtor := IsArrow and InDerivedCtor;
  if not Checking then KeepUpvalNames(T, FS);
  SetLength(Stub^.Names, Length(T^.Upvals));
  SetLength(Stub^.Flags, Length(T^.Upvals));
  for I := 0 to High(T^.Upvals) do
  begin
    Stub^.Names[I] := FS.UpvalNames[I];
    Fl := 0;
    if FindBinding(Stub^.Names[I], BF, S, J) then
    begin
      if S.Bindings[J].IsConst then Fl := Fl or efConst;
      if S.Bindings[J].IsFnName then Fl := Fl or efFnName;
      { a write through the upvalue may alias a mapped arguments object (10.4.4): assume one }
      if (S = BF.Scopes[0]) and (S.Bindings[J].Reg >= 1) and (S.Bindings[J].Reg <= BF.NParamRegs) then
        BF.ParamWritten := True;
    end;
    if InTDZ(Stub^.Names[I]) then Fl := Fl or efLexical;
    Stub^.Flags[I] := Fl;
  end;
  T^.Lazy := Stub;
end;

{ goal 4: a caller's binding with these flags stands between the eval and its variable environment, so a var or function
  of its name is a SyntaxError (19.2.1.3 step 3.d); a catch clause's is not (B.3.4) }
function ConflictsWithEvalVar(Fl: Integer): Boolean;
begin
  Result := (Fl and efSameFunc <> 0) and (Fl and efCatch = 0) and (Fl and (efLexical or efEvalConflict) <> 0);
end;

{ where a parameter starts for Istanbul's default-arg branch: the parser's record of it, else -1 }
function ParamStart(const P: TGocciaParameter): Integer;
begin
  if P.EndOffset > P.StartOffset then Result := P.StartOffset else Result := -1;
end;

function TCompiler.CompileFunction(const Name: UnicodeString; const Params: TGocciaParameterArray; Body: TGocciaASTNode;
  IsArrow, IsMethod, IsClassCtor, IsDerived, IsGenerator, IsAsync: Boolean; FieldInit: TGocciaClassDefinition;
  BodyNodes: TList<TGocciaASTNode>): PFuncTemplate;
var Outer, F: TFuncState; T: PFuncTemplate; I, R, J, NP, HomeNop, NTNop, CtorNop: Integer; Names, TopLex: TStringList; ObjMeth, NoArgs, StaticBlk: Boolean;
  Nodes: TList<TGocciaASTNode>; Skip: Integer; Ret: Integer; SavedNsInit: Boolean;
  Pair: TGocciaExpressionMap.TKeyValuePair; SavedGlobalTop, InitStatic, SavedParamInit: Boolean; PN: TStringList;
  K, SavedWith, Tmp: Integer; SloppyEval: Boolean; EnvName: UnicodeString; ParamNames, BodyEnvParams: TStringList;
  ParamsClose: Boolean; ArgKeep: array of Integer; B: Integer; PLine, PCol: Integer; PPos: Int64;
  SavedTail, SavedLine, SavedCol, MapTypesNop: Integer;
  CovFnIdx: Integer; CovLocBody, CovDecl: TGocciaCoverageLoc; CovHas: Boolean;
  VarTypes: TVarTypes; VarType: Byte; RetType: Integer;

  { strict-types: a parameter with a default has its annotation's type from its turn on. The value in Reg, the
    argument or the default, is checked there, and a failed check is located at the parameter }
  procedure CheckDefaultedParam(Idx, Reg: Integer);
  var Code, SavedLn, SavedCl: Integer;
  begin
    if not ProfileStrictTypes or Params[Idx].IsPattern or Params[Idx].IsOptional then Exit;
    Code := StrictTypeCode(Params[Idx].TypeAnnotation, nil);
    if Code = 0 then Exit;
    SavedLn := FS.CurLine;
    SavedCl := FS.CurCol;
    if Params[Idx].Line > 0 then
    begin
      FS.CurLine := Params[Idx].Line;
      FS.CurCol := Params[Idx].Column;
    end;
    Emit(Ins(opCheckType, Reg, 0, Code));
    FS.CurLine := SavedLn;
    FS.CurCol := SavedCl;
  end;

begin
  { coverage: the function as the source wrote it (CovFunctionNote), registered with Istanbul's decl and loc }
  CovFnIdx := -1;
  CovHas := PendingCovOn;
  if CovHas then
  begin
    PendingCovOn := False;
    if (Body <> nil) and (Body.Span.Coordinates <> nil) then
    begin
      CovLocBody := CovLocOf(Body);
      if PendingCovIdStart >= 0 then
        CovDecl := CoverageLocOfOffsets(PendingCovSpan, PendingCovIdStart, PendingCovIdEnd)
      else
      begin
        CovDecl := CoverageLocOfOffsets(PendingCovSpan, PendingCovStart, PendingCovStart);
        CovDecl.EndLine := CovDecl.StartLine;
        CovDecl.EndColumn := CovDecl.StartColumn + 1;
      end;
      if CovSourceMap <> nil then
      begin
        CovDecl := TranslateCoverageLoc(CovSourceMap, CovDecl);
        CovLocBody := TranslateCoverageLoc(CovSourceMap, CovLocBody);
      end;
      CovFnIdx := TGocciaCoverageTracker.Instance.RegisterFunction(SourceName, PendingCovName, CovDecl, CovLocBody);
      if CovFnIdx > $7FFFFF then CovFnIdx := -1;
    end;
  end;
  SavedGlobalTop := GlobalTop;   { a nested function's declarations are its own }
  SavedParamInit := InParamInit;
  InParamInit := False;
  GlobalTop := False;
  InitStatic := PendingInitStatic;
  PendingInitStatic := False;
  SloppyEval := NextSloppyEval;
  NextSloppyEval := False;
  SavedWith := WithCount;
  SavedNsInit := NsInitializing;
  NsInitializing := False;
  New(T);
  RegisterTemplate(T);
  FillChar(T^, SizeOf(TFuncTemplate), 0);
  T^.Name := KeptAtom(Name);
  { where coverage locates the function: its body's start (a hoisted declaration or a method is compiled away from
    where it stands), else where the compiler stands }
  if (Body <> nil) and (Body.Span.Coordinates <> nil) then
    Body.Span.Coordinates.PositionAtOffset(Body.Span.StartOffset, T^.DeclLine, T^.DeclCol)
  { a class's implicit constructor is not in the source (-1: no function of the source) }
  else if IsClassCtor and (Body = nil) then
    T^.DeclLine := -1
  else if FS <> nil then
  begin
    T^.DeclLine := FS.CurLine;
    T^.DeclCol := FS.CurCol;
  end;
  ObjMeth := ObjLiteralMethod;
  ObjLiteralMethod := False;
  NoArgs := PendingNoArguments;
  PendingNoArguments := False;
  StaticBlk := PendingStaticBlock;
  PendingStaticBlock := False;
  RetType := PendingRetType;
  PendingRetType := 0;
  T^.IsArrow := IsArrow; T^.IsMethod := IsMethod; T^.IsClassCtor := IsClassCtor; T^.IsDerived := IsDerived;
  T^.IsGenerator := IsGenerator; T^.IsAsync := IsAsync;
  T^.RestReg := -1; T^.ArgsReg := -1; T^.HomeReg := -1; T^.NewTargetReg := -1; T^.AsyncReg := -1;
  T^.ModuleId := CompilingModuleIdOf;
  T^.Prelude := CompilingPreludeOf;
  T^.SourceName := SourceName;
  if PendingStrict >= 0 then T^.IsStrict := PendingStrict = 1
  else if FS <> nil then T^.IsStrict := FS.Tpl^.IsStrict
  else T^.IsStrict := False;
  T^.TopLevel := FS = nil;
  { class code is strict; an object literal's method is a method (no constructor, no prototype) but not strict }
  if (IsMethod and not ObjMeth) or IsClassCtor then T^.IsStrict := True;
  if ObjMeth then T^.IsMethod := True;
  PendingStrict := -1;
  Outer := FS;
  F := TFuncState.Create;
  F.Parent := Outer;
  F.Tpl := T;
  F.ClearTemps := (Name = '<module>') and (Outer = nil);
  F.IsArrow := IsArrow;
  F.HomeReg := -1; F.NewTargetReg := -1;
  F.NoArguments := NoArgs;
  F.UsingCapReg := -1;
  F.IsStaticBlock := StaticBlk;
  if PendingNsEntry > 0 then
  begin
    { a namespace's body: its entry applies inside this function }
    WithFuncs[PendingNsEntry - 1] := F;
    F.IsNamespaceBody := True;
    PendingNsEntry := 0;
  end;
  { a generator's or async function's annotation is the type of what the call gives, a generator object or a promise,
    not of the value its body returns; a constructor has none }
  if not IsGenerator and not IsAsync and not IsClassCtor then F.RetType := RetType;
  F.PrivState := -1;
  F.PrivBody := Body;
  F.PrivNodes := BodyNodes;
  F.PrivParamsOk := True;
  for I := 0 to High(Params) do
    if Params[I].IsPattern or Assigned(Params[I].DefaultValue) then F.PrivParamsOk := False;
  if Outer <> nil then begin F.CurLine := Outer.CurLine; F.CurCol := Outer.CurCol; end;
  FS := F;
  if Outer <> nil then Inc(OtherCode, WrittenCode(Outer));
  F.Prof := Prof;
  if Prof <> nil then
  begin
    { the function as the parser recorded it: the top level at 0:0, a function at its node }
    if Outer = nil then begin PLine := 0; PCol := 0; end
    else if ProfLine >= 0 then begin PLine := ProfLine; PCol := ProfCol; end
    else begin PLine := T^.DeclLine; PCol := T^.DeclCol; end;
    ProfPositions.AddOrSetValue(T, (Int64(PLine) shl 32) or Int64(Cardinal(PCol)));
    if Outer <> nil then Prof.EnterTemplate(ProfTplName(Outer.Tpl), Outer.Tpl^.CodeLen, Name, ProfName, PLine, PCol)
    else Prof.EnterTemplate('', -1, '<module>', ProfName, 0, 0);
  end;
  ProfLine := -1;
  if Length(PresetUpvals) > 0 then
  begin
    if Length(PresetUpvals) > MAX_UPVALS then
      raise ECompileError.CreateFmt('Too many upvalues in one function: more than %d', [MAX_UPVALS]);
    SetLength(T^.Upvals, Length(PresetUpvals));
    for I := 0 to High(PresetUpvals) do
    begin
      F.AddUpvalName(PresetUpvals[I]);
      T^.Upvals[I].FromParentLocal := True;
      T^.Upvals[I].Index := I;
    end;
    PresetUpvals := nil;
  end;
  try
    PushScope(True);
    { R0 = this }
    if IsArrow then AllocReg else DeclareInScopeInternal(FS.Scopes[0], '%this', False);
    NP := 0;
    for I := 0 to High(Params) do
      if not Params[I].IsRest then Inc(NP);
    T^.NumParams := NP;
    T^.SimpleParams := True;
    for I := 0 to High(Params) do
      if Params[I].IsRest or Params[I].IsPattern or Assigned(Params[I].DefaultValue) then T^.SimpleParams := False;
    T^.Length := 0;
    for I := 0 to High(Params) do
    begin
      if Params[I].IsRest or Assigned(Params[I].DefaultValue) then Break;
      Inc(T^.Length);
    end;
    { 15.3 ArrowParameters[?Await]: in a class static block (15.7.1 ContainsAwait) await names nothing }
    F.ParamAwait := IsArrow and (Outer <> nil) and (Outer.IsStaticBlock or Outer.ParamAwait);
    { a body the parser skipped (Goccia.Lazy): the header and the upvalues; the first call compiles it }
    if Body is TGocciaLazyFunctionBody then
    begin
      MakeLazyStub(T, Name, TGocciaLazyFunctionBody(Body).LazyId, IsArrow, IsGenerator, IsAsync, IsMethod,
        IsClassCtor, IsDerived, ObjMeth, NoArgs, StaticBlk);
      while FS.ScopeCount > 0 do
      begin
        Dec(FS.ScopeCount);
        FS.Scopes[FS.ScopeCount].Free;
      end;
      Exit(T);
    end;
    { parameter registers 1..NP, in order; patterns get a hidden name }
    J := 0;
    for I := 0 to High(Params) do
      if not Params[I].IsRest then
      begin
        Inc(J);
        { 15.2.1 / 15.3.1: eval and arguments are not parameter names in strict code }
        if T^.IsStrict and not Params[I].IsPattern and ((Params[I].Name = 'eval') or (Params[I].Name = 'arguments')) then
          RaiseEarlyError('Unexpected eval or arguments in strict mode', Params[I].Line, Params[I].Column);
        { a parameter name tested against the names before it, then recorded }
        if Prof <> nil then Prof.Count(ccParameterNameProbes, 2);
        if Params[I].IsPattern then DeclareLocalInternal('%param' + IntToStr(J), False)
        else if FS.Scopes[FS.ScopeCount - 1].Find(Params[I].Name) >= 0 then
        begin
          { a repeated name (non-strict simple parameters): each position keeps its register, the name is the
            last one's (10.2.11 step 22: the later binding's value wins) }
          K := DeclareLocalInternal('%dupparam' + IntToStr(J), False);
          FS.Scopes[FS.ScopeCount - 1].Bindings[FS.Scopes[FS.ScopeCount - 1].Find(Params[I].Name)].Reg := K;
        end
        else DeclareLocal(Params[I].Name, False, Params[I].Line, Params[I].Column);
      end;
    F.NParamRegs := J;
    MapTypesNop := -1;
    if not IsArrow then
    begin
      F.HomeReg := DeclareInScopeInternal(FS.Scopes[0], '%home', True);
      F.NewTargetReg := DeclareInScopeInternal(FS.Scopes[0], '%newtarget', True);
      F.ArgsReg := DeclareInScopeInternal(FS.Scopes[0], '%arguments', False);
    end
    else F.ArgsReg := -1;
    for I := 0 to High(Params) do
      if Params[I].IsRest then
      begin
        if Params[I].IsPattern then T^.RestReg := DeclareLocalInternal('%rest', False)
        else T^.RestReg := DeclareLocal(Params[I].Name, False, Params[I].Line, Params[I].Column);
      end;
    { an async function keeps its promise in a register: it is saved and restored with the others at each await }
    { an async function's promise, an async generator's request queue: saved with the other registers }
    if IsAsync then T^.AsyncReg := DeclareInScopeInternal(FS.Scopes[0], '%promise', False);
    HomeNop := Emit(Ins(opNop, 0, 0, 0));
    NTNop := Emit(Ins(opNop, 0, 0, 0));
    F.CtorReg := -1;
    if IsClassCtor and IsDerived then
    begin
      F.CtorReg := DeclareInScopeInternal(FS.Scopes[0], '%ctor', True);
      CtorNop := Emit(Ins(opNop, 0, 0, 0));
    end;
    if SloppyEval and not T^.IsStrict and not ((Outer <> nil) and Outer.IsEvalOuter) then
    begin
      { 10.2.11 / 19.2.1.3: the variable environment a non-strict direct eval in this function (its parameter
        expressions too) adds its var and function declarations to, made on entry; the function's own
        bindings shadow it, so it sits between them and the enclosing scopes }
      EnvName := '%evalenv' + IntToStr(WithSerial);
      Inc(WithSerial);
      R := DeclareLocalInternal(EnvName, False);
      Tmp := AllocReg;
      Emit(Ins(opNewObj, R, 0, 4));
      Emit(Ins(opLoadNull, Tmp, 0, 0));
      Emit(Ins(opSetProtoLit, R, Tmp, 0));
      FreeTo(Tmp);
      PushWithEntry(EnvName, FS, 0, 1, 0);
    end;
    { strict-types: an annotated parameter's argument is checked on entry, before the parameter list's code runs
      (a default can read it, or replace it), and so is every later store }
    if ProfileStrictTypes then
    begin
      { an optional parameter is not checked (its type admits undefined); one with a default is checked at its
        turn, once the default applies (CheckDefaultedParam); a rest parameter's type applies to later stores
        only }
      J := 0;
      for I := 0 to High(Params) do
      begin
        if not Params[I].IsRest then Inc(J);
        if Params[I].IsPattern or (Params[I].TypeAnnotation = '') or Params[I].IsOptional then Continue;
        K := StrictTypeCode(Params[I].TypeAnnotation, nil);
        if K = 0 then Continue;
        if not Params[I].IsRest and not Assigned(Params[I].DefaultValue) then
        begin
          { a failed check is located at the parameter it is for }
          SavedLine := FS.CurLine;
          SavedCol := FS.CurCol;
          if Params[I].Line > 0 then
          begin
            FS.CurLine := Params[I].Line;
            FS.CurCol := Params[I].Column;
          end;
          Emit(Ins(opCheckType, J, 0, K));
          FS.CurLine := SavedLine;
          FS.CurCol := SavedCol;
        end;
        SetBindingType(UnicodeString(Params[I].Name), K);
      end;
      if not IsArrow and not T^.IsStrict and T^.SimpleParams and (NP > 0) and ProfileArgumentsObject then
        MapTypesNop := Emit(Ins(opNop, 0, 0, 0));
    end;
    { default values and destructuring of parameters }
    J := 0;
    InParamInit := True;
    if not T^.SimpleParams then
    begin
      { 10.2.11 with parameter expressions: each parameter is uninitialized until its own turn }
      FS.ParamTDZ := NewNameList;
      for I := 0 to High(Params) do
        if Params[I].IsPattern then PatternNames(Params[I].Pattern, FS.ParamTDZ)
        else FS.ParamTDZ.Add(Params[I].Name);
      { a pattern parameter's names are bindings from the start, uninitialized until the pattern binds them: a
        closure in an earlier default reaches them (and finds them in their dead zone until then) }
      PN := NewNameList;
      try
        for I := 0 to High(Params) do
          if Params[I].IsPattern then
          begin
            PN.Clear;
            PatternNames(Params[I].Pattern, PN);
            DeclaringLexical := True;
            try
              for K := 0 to PN.Count - 1 do
                if FS.Scopes[FS.ScopeCount - 1].Find(PN[K]) < 0 then
                  DeclareLocal(PN[K], False, TGocciaASTNode(PN.Objects[K]));
            finally
              DeclaringLexical := False;
            end;
          end;
      finally
        PN.Free;
      end;
      { a closure an initializer makes may run before a later parameter's turn (or its own): the plain parameters
        then hold the hole until their turn, their arguments kept aside, and are dead-zone bindings while the
        initializers compile, so the closure checks them }
      ParamsClose := False;
      for I := 0 to High(Params) do
      begin
        { each parameter visited, and each initializer's source checked for a closure }
        if Prof <> nil then
        begin
          Prof.Count(ccParameterInitializerVisits);
          if Assigned(Params[I].DefaultValue) or Params[I].IsPattern then
            Prof.Count(ccParameterInitializerSourceChecks);
        end;
        if (Assigned(Params[I].DefaultValue) and MakesClosure(Params[I].DefaultValue)) or
           (Params[I].IsPattern and MakesClosure(Params[I].Pattern)) then ParamsClose := True;
      end;
      if ParamsClose then
      begin
        SetLength(ArgKeep, Length(Params));
        K := 0;
        for I := 0 to High(Params) do
        begin
          ArgKeep[I] := -1;
          if not Params[I].IsRest then Inc(K);
          if Params[I].IsPattern then Continue;
          if Params[I].IsRest then R := T^.RestReg else R := K;
          B := FS.Scopes[0].Find(Params[I].Name);
          if (B < 0) or (FS.Scopes[0].Bindings[B].Reg <> R) then Continue;
          ArgKeep[I] := DeclareInScopeInternal(FS.Scopes[0], '%argkeep' + IntToStr(I), False);
          Emit(Ins(opMov, ArgKeep[I], R, 0));
          Emit(Ins(opLoadHole, R, 0, 0));
          FS.Scopes[0].Bindings[B].IsLexical := True;
          FS.Scopes[0].Bindings[B].Initialized := False;
          FS.Scopes[0].Bindings[B].HoleNop := -1;
        end;
      end;
    end;
    for I := 0 to High(Params) do
    begin
      if not Params[I].IsRest then Inc(J);
      if Params[I].IsRest then
      begin
        if Params[I].IsPattern then BindPattern(Params[I].Pattern, T^.RestReg, True, False)
        else if (Length(ArgKeep) > I) and (ArgKeep[I] >= 0) then
        begin
          Emit(Ins(opMov, T^.RestReg, ArgKeep[I], 0));
          MarkInitialized(Params[I].Name);
        end;
        Continue;
      end;
      if Params[I].IsPattern then R := FS.Scopes[0].Bindings[FS.Scopes[0].Find('%param' + IntToStr(J))].Reg
      else R := J;
      if (Length(ArgKeep) > I) and (ArgKeep[I] >= 0) then
      begin
        { the argument (or the default) goes to the parameter at its turn; until then it holds the hole }
        if Assigned(Params[I].DefaultValue) then
        begin
          Skip := EmitJ(opJNotUndef, ArgKeep[I], 0);
          if CompileCoverage then
            CovDefaultArg(Params[I].DefaultValue.Span, ParamStart(Params[I]), Params[I].DefaultValue);
          ExprToNamed(Params[I].DefaultValue, ArgKeep[I], Params[I].Name);
          PatchHere(Skip);
          CheckDefaultedParam(I, ArgKeep[I]);
        end;
        Emit(Ins(opMov, R, ArgKeep[I], 0));
        MarkInitialized(Params[I].Name);
      end
      else if Assigned(Params[I].DefaultValue) then
      begin
        Skip := EmitJ(opJNotUndef, R, 0);
        if CompileCoverage then
          CovDefaultArg(Params[I].DefaultValue.Span, ParamStart(Params[I]), Params[I].DefaultValue);
        { 10.2.11 / 8.4.5: an anonymous function default of a plain parameter takes its name }
        if Params[I].IsPattern then ExprTo(Params[I].DefaultValue, R)
        else ExprToNamed(Params[I].DefaultValue, R, Params[I].Name);
        PatchHere(Skip);
        CheckDefaultedParam(I, R);
      end;
      if Params[I].IsPattern then BindPattern(Params[I].Pattern, R, True, False);
      if FS.ParamTDZ <> nil then
      begin
        if Params[I].IsPattern then
        begin
          PN := NewNameList;
          try
            PatternNames(Params[I].Pattern, PN);
            for K := 0 to PN.Count - 1 do
              if FS.ParamTDZ.IndexOf(PN[K]) >= 0 then FS.ParamTDZ.Delete(FS.ParamTDZ.IndexOf(PN[K]));
          finally
            PN.Free;
          end;
        end
        else if FS.ParamTDZ.IndexOf(Params[I].Name) >= 0 then FS.ParamTDZ.Delete(FS.ParamTDZ.IndexOf(Params[I].Name));
      end;
    end;
    FreeAndNil(FS.ParamTDZ);
    { the parameters kept in a dead zone are ordinary bindings again in the body }
    for I := 0 to High(ArgKeep) do
      if ArgKeep[I] >= 0 then
      begin
        B := FS.Scopes[0].Find(Params[I].Name);
        if B >= 0 then FS.Scopes[0].Bindings[B].IsLexical := False;
      end;
    InParamInit := False;
    F.ParamAwait := False;
    if SloppyEval and not T^.SimpleParams and not T^.IsStrict and not ((Outer <> nil) and Outer.IsEvalOuter) then
    begin
      { 10.2.11 step 28: with parameter expressions the body has a variable environment of its own, between the
        parameters and the body; a non-strict eval in the body declares its vars there, so one named like a
        parameter shadows it for the body only (the closures in the parameter list, compiled already, keep it).
        The parameters are marked so the body asks that environment first (WithsFor, kind 4) }
      BodyEnvParams := NewNameList;
      try
        for I := 0 to High(Params) do
          if Params[I].IsPattern then PatternNames(Params[I].Pattern, BodyEnvParams)
          else BodyEnvParams.Add(Params[I].Name);
        for I := 0 to BodyEnvParams.Count - 1 do
        begin
          J := FS.Scopes[0].Find(BodyEnvParams[I]);
          if J >= 0 then FS.Scopes[0].Bindings[J].IsParam := True;
        end;
      finally
        BodyEnvParams.Free;
      end;
      F.HasBodyEvalEnv := True;
      EnvName := '%evalenvb' + IntToStr(WithSerial);
      Inc(WithSerial);
      R := DeclareLocalInternal(EnvName, False);
      Tmp := AllocReg;
      Emit(Ins(opNewObj, R, 0, 4));
      Emit(Ins(opLoadNull, Tmp, 0, 0));
      Emit(Ins(opSetProtoLit, R, Tmp, 0));
      FreeTo(Tmp);
      PushWithEntry(EnvName, FS, 0, 4, 0);
    end;
    if DefaultSuperForward then
    begin
      // constructor(...args) { super(...args); }
      DefaultSuperForward := False;
      R := AllocRegs(3);
      Emit(Ins(opMov, R + 2, T^.RestReg, 0));
      Emit(Ins(opSuperCallV, R, 0, 0));
      FreeTo(R);
    end;
    { a class's instance or static initializer (see CompileClass) }
    if Assigned(FieldInit) then EmitClassInit(FieldInit, InitStatic);
    { body }
    if Assigned(BodyNodes) then Nodes := BodyNodes
    else if Body is TGocciaBlockStatement then Nodes := TList<TGocciaASTNode>(TGocciaBlockStatement(Body).Nodes)
    else Nodes := nil;
    if Nodes <> nil then
    begin
      Names := NewNameList;
      ParamNames := nil;
      VarTypes := nil;
      try
        if ProfileStrictTypes then VarTypes := TVarTypes.Create(TSeededUnicodeStringComparer.Create);
        for I := 0 to Nodes.Count - 1 do CollectVarNames(Nodes[I], Names, VarTypes);
        if not T^.SimpleParams then
        begin
          ParamNames := NewNameList;
          for I := 0 to High(Params) do
            if Params[I].IsPattern then PatternNames(Params[I].Pattern, ParamNames)
            else ParamNames.Add(Params[I].Name);
          { 10.2.11 step 28: a top-level function declaration's name is one of varNames too, so one named like a
            parameter gets its own binding in the separate variable environment (closures in the parameters keep
            the parameter) }
          for I := 0 to Nodes.Count - 1 do
            if Nodes[I] is TGocciaFunctionDeclaration then
            begin
              { the IndexOf calls read lists as long as the source: a look at the limits at every declaration }
              CheckCompileLimitsNow;
              if (ParamNames.IndexOf(TGocciaFunctionDeclaration(Nodes[I]).Name) >= 0) and
                 (Names.IndexOf(TGocciaFunctionDeclaration(Nodes[I]).Name) < 0) then
                Names.AddObject(TGocciaFunctionDeclaration(Nodes[I]).Name, Nodes[I]);
            end;
        end;
        if not T^.IsStrict and (Goal <> 3) then
        begin
          { B.3.2: block-level functions of non-strict code also get a var binding }
          TopLex := NewNameList;
          try
            LexNamesOf(Nodes, TopLex);
            { a namespace's body: the names it exports read and write its object's property, which a block
              function's var binding of the name would hide }
            if FS.IsNamespaceBody then
              for I := WithCount - 1 downto 0 do
                if (WithKinds[I] = 5) and (WithFuncs[I] = FS) and (WithExports[I] <> nil) then
                begin
                  TopLex.AddStrings(WithExports[I]);
                  Break;
                end;
            for I := 0 to High(Params) do
              if Params[I].IsPattern then PatternNames(Params[I].Pattern, TopLex)
              else TopLex.Add(Params[I].Name);
            if (Outer <> nil) and Outer.IsEvalOuter then
              for I := 0 to Outer.Scopes[0].Count - 1 do
                if ConflictsWithEvalVar(EvalFlags[Outer.Scopes[0].Bindings[I].Reg]) then
                  TopLex.Add(Outer.Scopes[0].Bindings[I].Name);
            CollectAnnexB(Nodes, TopLex, Names);
          finally
            TopLex.Free;
          end;
        end;
        if (Outer <> nil) and Outer.IsEvalOuter then EvalDeclarations(Nodes, Names, T^.IsStrict);
        if ((Outer = nil) and (Goal in [1, 2])) or
           ((Outer <> nil) and Outer.IsEvalOuter and Outer.GlobalVarEnv and not T^.IsStrict) then
        begin
          GlobalTop := True;
          DeclareGlobals(T, Nodes, Names, VarTypes);
          Names.Clear;
        end;
        for I := 0 to Names.Count - 1 do
        begin
          CountStep;
          if (Names[I] = 'arguments') and (F.ArgsReg >= 0) and (FS.Scopes[0].Find('arguments') < 0) and
            ProfileArgumentsObject then
          begin
            { 10.2.11 step 27: a var named arguments is the arguments object's binding, initialized to it; with
              parameter expressions (step 28) a binding of the separate variable environment, so closures in
              the parameters keep seeing the object }
            F.ArgsUsed := True;
            F.ArgsEscaped := True;
            if T^.SimpleParams then FS.Scopes[0].Add('arguments', F.ArgsReg, False)
            else
            begin
              R := DeclareLocal('arguments', False, TGocciaASTNode(Names.Objects[I]));
              Emit(Ins(opMov, R, F.ArgsReg, 0));
            end;
          end
          else if not T^.SimpleParams and (ParamNames <> nil) and (ParamNames.IndexOf(Names[I]) >= 0) and
                  (FS.Scopes[0].Find(Names[I]) >= 0) then
          begin
            { 10.2.11 step 28.f: a var named like a parameter is a new binding of the separate variable
              environment, initialized to the parameter's value }
            K := FS.Scopes[0].Find(Names[I]);
            R := AllocReg;
            if R >= Length(FS.VarRegs) then SetLength(FS.VarRegs, R * 2 + 16);
            Inc(FS.VarRegs[R]);
            Emit(Ins(opMov, R, FS.Scopes[0].Bindings[K].Reg, 0));
            FS.Scopes[0].Bindings[K].Reg := R;
            FS.Scopes[0].Bindings[K].IsParam := False;
            { strict-types: the new binding has no type of its own; a typed parameter's type stays the
              parameter's }
            FS.Scopes[0].Bindings[K].LType := 0;
          end
          else if FS.Scopes[0].Find(Names[I]) < 0 then
          begin
            R := DeclareLocal(Names[I], False, TGocciaASTNode(Names.Objects[I]));
            { a call fills the registers past the arguments with undefined: only code that ran before
              (parameter defaults, destructuring, fields) can have left something in this one }
            if T^.CodeLen > NTNop + 1 then Emit(Ins(opLoadUndef, R, 0, 0));
          end;
        end;
        { Every store uses the binding's type, including stores compiled before its declaration.
          A var sharing a parameter keeps the parameter's type. }
        if VarTypes <> nil then
          for I := 0 to Names.Count - 1 do
          begin
            CountStep;
            if VarTypes.TryGetValue(Names[I], VarType) then
            begin
              K := FS.Scopes[0].Find(Names[I]);
              if (K >= 0) and (FS.Scopes[0].Bindings[K].LType = 0) then FS.Scopes[0].Bindings[K].LType := VarType;
            end;
          end;
      finally
        VarTypes.Free;
        Names.Free;
        ParamNames.Free;
      end;
      if (EvalEnvNames <> nil) and (Outer <> nil) and Outer.IsEvalOuter then
      begin
        { 19.2.1.3 step 16.b: each var the caller's function does not bind becomes a deletable binding of its
          eval environment, undefined unless it is already there }
        Tmp := AllocRegs(2);
        LoadIdentInternal(EvalVarEnv, Tmp);
        for I := 0 to EvalEnvNames.Count - 1 do
        begin
          Emit(Ins(opWithHas, Tmp + 1, Tmp, AtomConst(EvalEnvNames[I])));
          J := EmitJ(opJT, Tmp + 1, 0);
          Emit(Ins(opLoadUndef, Tmp + 1, 0, 0));
          Emit(Ins(opDefField, Tmp, Tmp + 1, NewIC(EvalEnvNames[I])));
          PatchHere(J);
        end;
        FreeTo(Tmp);
        FreeAndNil(EvalEnvNames);
      end;
      { before the hoisted functions, which capture them }
      if (Outer = nil) and (Goal = 3) then EmitModuleCaches;
      HoistBlock(Nodes);
      FreeAndNil(EvalSkipLocal);
      if (Outer = nil) and (Goal = 3) then EmitModulePrologue;
      { a generator is made once its declarations are instantiated (its parameters evaluated) }
      if IsGenerator then Emit(Ins(opGenStart, 0, 0, 0));
      { coverage: the function counts from the start of its body (after its parameters, and for a generator at the
        first resumption), and a directive prologue's strings are no statements (a class static block has no
        prologue: its strings are statements) }
      if CovFnIdx >= 0 then Emit(Ins(opCovFn, 0, 0, CovFnIdx));
      if CompileCoverage and not StaticBlk then
        for I := 0 to Nodes.Count - 1 do
        begin
          if not ((Nodes[I] is TGocciaExpressionStatement) and
             (TGocciaExpressionStatement(Nodes[I]).Expression is TGocciaLiteralExpression) and
             (TGocciaLiteralExpression(TGocciaExpressionStatement(Nodes[I]).Expression).Kind = lkString) and
             not TGocciaExpressionStatement(Nodes[I]).Expression.Parenthesized) then Break;
          SetLength(CovDirectives, Length(CovDirectives) + 1);
          CovDirectives[High(CovDirectives)] := Nodes[I];
        end;
      if GlobalTop then
      begin
        GlobalTop := False;
        if (Outer = nil) and not Checking then
          { each top-level let, const and class register becomes a global lexical binding's cell }
          for I := 0 to High(T^.GdiLex) do
          begin
            CountStep;
            ResolveLocal(FS, StrToUnicode(T^.GdiLex[I]), R);
            Emit(Ins(opMakeGLex, R, 0, I));
          end;
      end;
      if ReturnLast and ((Outer = nil) or Outer.IsEvalOuter) and (Nodes.Count > 0) then
      begin
        { the script's value: its statement list's completion value }
        ReturnLast := False;
        Ret := AllocReg;
        Emit(Ins(opLoadUndef, Ret, 0, 0));
        F.CplP1 := Ret + 1;
        F.CplSkip := EvalStrictPrefixOf;
        ClearEvalStrictPrefix;   { consumed: eval code this code runs is compiled on its own }
        StmtNodes(Nodes);
        F.CplP1 := 0;
        Emit(Ins(opRet, Ret, 0, 0));
      end
      else
        StmtNodes(Nodes);
      { strict-types: running off the end returns undefined, a failed check located at the body's closing brace }
      Tmp := 0; K := 0;
      if (F.RetType <> 0) and (Body.Span.Coordinates <> nil) then
        Body.Span.Coordinates.PositionAtOffset(Body.Span.EndOffset - 1, Tmp, K);
      EmitReturnUndefined(Tmp, K);
    end
    else if Body is TGocciaExpression then
    begin
      { a concise body's expression is a tail position as a return's is (15.10.1) }
      Ret := AllocReg;
      SavedTail := TailCallCount;
      if TailEligible then CollectTailCalls(TGocciaExpression(Body));
      { coverage: the body is the return statement Istanbul turns it into, counted on each call }
      if CovFnIdx >= 0 then
      begin
        Emit(Ins(opCovFn, 0, 0, CovFnIdx));
        if IsArrow then CovCountNode(Body);
      end;
      ExprTo(TGocciaExpression(Body), Ret);
      TailCallCount := SavedTail;
      EmitReturnCheck(Ret, Body.Line, Body.Column);
      Emit(Ins(opRet, Ret, 0, 0));
    end
    else
      Emit(Ins(opRetUndef, 0, 0, 0));
    if F.HomeUsed then
    begin
      T^.Code[HomeNop] := Ins(opLoadHome, F.HomeReg, 0, 0);
      T^.HomeReg := F.HomeReg;
    end;
    if F.ArgsUsed then
    begin
      T^.ArgsReg := F.ArgsReg;
      { the function makes its arguments object after all: arguments.length reads it (CompileMember) }
      for I := 0 to High(F.ArgLenSites) do
        T^.Code[F.ArgLenSites[I]] := Ins(opGetLength, InsA(T^.Code[F.ArgLenSites[I]]), F.ArgsReg, F.ArgLenICs[I]);
    end;
    T^.MappedArgs := F.ArgsUsed and not T^.IsStrict and T^.SimpleParams and (F.NParamRegs > 0) and
      (F.ParamWritten or F.ArgsEscaped or SloppyEval);
    if T^.MappedArgs and (MapTypesNop >= 0) then FinishMappedArgTypes(MapTypesNop);
    if F.CtorUsed then T^.Code[CtorNop] := Ins(opLoadCallee, F.CtorReg, 0, 0);
    if F.NewTargetUsed then
    begin
      T^.Code[NTNop] := Ins(opLoadNewTarget, F.NewTargetReg, 0, 0);
      T^.NewTargetReg := F.NewTargetReg;
    end;
    while FS.ScopeCount > 0 do
    begin
      Dec(FS.ScopeCount);
      FS.Scopes[FS.ScopeCount].Free;
    end;
    if T^.MaxRegs < NP + 4 then T^.MaxRegs := NP + 4;
    Inc(T^.MaxRegs, 2);   { scratch for natives }
    { the unused placeholders (the prologue's included) are dropped: calls start at the first instruction }
    CompactNops(T, F.Relative, F.FarTarget);
    SetLength(T^.Consts, F.NConsts);
    SetLength(T^.ICs, F.NICs);
    { the functions inside may have taken what the arrays had room for }
    if T^.CodeLen > MaxCode then raise EHeapExternalMemoryLimit.Create(SErrorMemoryLimitExceeded);
    Inc(OtherCode, T^.CodeLen);
    SetLength(T^.Code, T^.CodeLen);
    SetLength(T^.Lines, T^.CodeLen);
    SetLength(T^.Cols, T^.CodeLen);
    T^.EntryPC := 0;
    if not Checking then KeepUpvalNames(T, F);
    FinishTemplate(T);
    Result := T;
  finally
    { back to the function around it }
    if (Prof <> nil) and (Outer <> nil) and ProfPositions.TryGetValue(Outer.Tpl, PPos) then
      Prof.EnterTemplate(ProfTplName(T), T^.CodeLen, '', ProfName, Integer(PPos shr 32),
        Integer(PPos and $FFFFFFFF));
    FS := Outer;
    if Outer <> nil then Dec(OtherCode, WrittenCode(Outer));
    { a compile error leaves the function's scopes and loops open (PopScope and EndLoop free each on the way out
      otherwise) }
    while F.ScopeCount > 0 do
    begin
      Dec(F.ScopeCount);
      F.Scopes[F.ScopeCount].Free;
    end;
    while F.LoopCount > 0 do
    begin
      Dec(F.LoopCount);
      FreeAndNil(F.Loops[F.LoopCount].Labels);
    end;
    FreeAndNil(F.PendingLabels);
    FreeAndNil(F.ParamTDZ);
    F.Free;
    GlobalTop := SavedGlobalTop;
    InParamInit := SavedParamInit;
    WithCount := SavedWith;
    NsInitializing := SavedNsInit;
  end;
end;

{ 8.4.5 NamedEvaluation where the target is a plain identifier: an anonymous function or class takes its name }
procedure TCompiler.ExprToNamed(E: TGocciaExpression; Dest: Integer; const Name: UnicodeString);
begin
  if (E is TGocciaFunctionExpression) or (E is TGocciaArrowFunctionExpression) then CompileFuncExpr(E, Dest, Name)
  else if E is TGocciaClassExpression then CompileClass(TGocciaClassExpression(E).ClassDefinition, E, Dest, Name)
  else ExprTo(E, Dest);
end;

procedure TCompiler.CompileFuncExpr(E: TGocciaExpression; Dest: Integer; const NameHint: UnicodeString);
var T: PFuncTemplate; FE: TGocciaFunctionExpression; AE: TGocciaArrowFunctionExpression; Self_: Integer;
  NameScope: Boolean;
begin
  if E is TGocciaArrowFunctionExpression then
  begin
    AE := TGocciaArrowFunctionExpression(E);
    NextSloppyEval := deuSloppyDirectEval in AE.DirectEvalUsage;
    { an arrow's own "use strict" directive makes its code strict (11.2.2) }
    if HasUseStrictDirective(AE.Body) then PendingStrict := 1;
    if CompileCoverage then CovFunctionNote(AE.Span, -1, '');
    T := ProfAt(AE).Returning(AE.ReturnType).CompileFunction(NameHint, AE.Parameters, AE.Body, True, False, False, False, False, AE.IsAsync);
    T^.SourceRange := AE.SourceRange;
    EmitClosure(Dest, T);
  end
  else if E is TGocciaFunctionExpression then
  begin
    FE := TGocciaFunctionExpression(E);
    { 15.2.1 / 15.5.1 / 15.8.1: the expression's own name is in its own [Await] / [Yield] context }
    if ((FE.Name = 'await') and FE.IsAsync) or ((FE.Name = 'yield') and (FE.IsGenerator or FE.ParsedInStrictMode)) then
      RaiseNameEarlyError('Unexpected reserved word ''' + FE.Name + '''', FE.Name, FE);
    { a named function expression can call itself by name: bind it in a scope around the function }
    NameScope := (FE.Name <> '') and not DynFuncAnonymous;
    DynFuncAnonymous := False;
    if NameScope then
    begin
      PushScope;
      NoIdentCheck := True;
      try
        Self_ := DeclareLocal(FE.Name, True, FE);
        with FS.Scopes[FS.ScopeCount - 1] do Bindings[Find(FE.Name)].IsFnName := True;
      finally
        NoIdentCheck := False;
      end;
    end
    else Self_ := -1;
    PendingStrict := Ord(FE.ParsedInStrictMode);
    NextSloppyEval := deuSloppyDirectEval in FE.DirectEvalUsage;
    { an object literal's method is an ObjectMethod, anonymous for Istanbul; a function expression has its own name }
    if CompileCoverage then
    begin
      if ObjLiteralMethod then CovFunctionNote(FE.Span, -1, '') else CovFunctionNote(FE.Span, -1, FE.Name);
    end;
    if FE.Name <> '' then
      T := ProfAt(FE).Returning(FE.ReturnType).CompileFunction(FE.Name, FE.Parameters, FE.Body, False, False, False, False, FE.IsGenerator, FE.IsAsync)
    else
      T := ProfAt(FE).Returning(FE.ReturnType).CompileFunction(NameHint, FE.Parameters, FE.Body, False, False, False, False, FE.IsGenerator, FE.IsAsync);
    T^.SourceRange := FE.SourceRange;
    if NameScope then
    begin
      EmitClosure(Self_, T);
      Emit(Ins(opMov, Dest, Self_, 0));
      PopScope;
    end
    else
      EmitClosure(Dest, T);
  end
  else if E is TGocciaObjectMethodDefinition then
  begin
    ObjLiteralMethod := True;
    CompileFuncExpr(TGocciaObjectMethodDefinition(E).FunctionExpression, Dest, NameHint);
  end
  else
    raise ECompileError.Create('not a function: ' + E.ClassName);
end;

{ ---------------- hoisting ---------------- }

threadvar
  { thread-owned: what holds of a Pascal class, whichever engine asks }
  VarNameKinds: TKindCache;
const
  VarNameClasses: array[0..11] of TClass = (TGocciaVariableDeclaration, TGocciaDestructuringDeclaration,
    TGocciaBlockStatement, TGocciaIfStatement, TGocciaForStatement, TGocciaWhileStatement,
    TGocciaDoWhileStatement, TGocciaForOfStatement, TGocciaForInStatement, TGocciaTryStatement,
    TGocciaSwitchStatement, TGocciaWithStatement);
  VARNAME_BLOCK = 2;

{ runs for every statement; most hold no var binding, and CollectVarNamesOf's
  string temporaries cost an exception frame per call }
{ the let / const / class names a statement list declares (its function declarations are not included) }
threadvar
  { thread-owned: what holds of a Pascal class, whichever engine asks }
  LexNameKinds, AnnexBKinds: TKindCache;
const
  { the nodes LexNamesOf reads a name from }
  LexNameClasses: array[0..5] of TClass = (TGocciaVariableDeclaration, TGocciaDestructuringDeclaration,
    TGocciaClassDeclaration, TGocciaEnumDeclaration, TGocciaExportDefaultDeclaration, TGocciaNamespaceDeclaration);
  LEXNAME_NAMESPACE = 5;
  { the nodes the Annex B walk looks at or into }
  AnnexBClasses: array[0..10] of TClass = (TGocciaFunctionDeclaration, TGocciaBlockStatement, TGocciaIfStatement,
    TGocciaForStatement, TGocciaForOfStatement, TGocciaForInStatement, TGocciaWhileStatement,
    TGocciaDoWhileStatement, TGocciaWithStatement, TGocciaTryStatement, TGocciaSwitchStatement);
  { AnnexBClasses' positions read by name; the function declaration counts only in a list }
  ANNEXB_FUNCTION = 0;
  ANNEXB_BLOCK = 1;

procedure LexNamesOf(L: TList<TGocciaASTNode>; Out_: TStringList);
var I, K, Steps: Integer; N: TGocciaASTNode; VD: TGocciaVariableDeclaration;
begin
  Steps := COMPILE_LIMIT_STEPS;
  for I := 0 to L.Count - 1 do
  begin
    Dec(Steps);
    if Steps <= 0 then CheckCompileLimits(Steps);
    N := L[I];
    K := KindOf(LexNameKinds, LexNameClasses, N);
    if K = Length(LexNameClasses) then Continue;
    { a namespace that runs binds its name lexically, as its own binding or the one it merges with: a block
      function of its name gets no var (B.3.2.1), which would replace the namespace's object }
    if K = LEXNAME_NAMESPACE then
    begin
      if TGocciaNamespaceDeclaration(N).IsInstantiated then Out_.Add(TGocciaNamespaceDeclaration(N).Name);
      Continue;
    end;
    if (N is TGocciaVariableDeclaration) and not TGocciaVariableDeclaration(N).IsVar then
    begin
      VD := TGocciaVariableDeclaration(N);
      for K := 0 to High(VD.Variables) do
        if VD.Variables[K].IsPattern then PatternNames(VD.Variables[K].Pattern, Out_)
        else Out_.Add(VD.Variables[K].Name);
    end
    else if (N is TGocciaDestructuringDeclaration) and not TGocciaDestructuringDeclaration(N).IsVar then
      PatternNames(TGocciaDestructuringDeclaration(N).Pattern, Out_)
    else if N is TGocciaClassDeclaration then Out_.Add(TGocciaClassDeclaration(N).ClassDefinition.Name)
    else if N is TGocciaEnumDeclaration then Out_.Add(TGocciaEnumDeclaration(N).Name)
    { a default export that declares a named class: the name is a lexical binding of the module (16.2.3.7),
      which its hoisted functions capture }
    else if (N is TGocciaExportDefaultDeclaration) and TGocciaExportDefaultDeclaration(N).IsDirectDeclaration and
            (TGocciaExportDefaultDeclaration(N).Expression is TGocciaClassExpression) then
      Out_.Add(TGocciaExportDefaultDeclaration(N).LocalName);
  end;
end;

function NewNameList: TStringList;
begin
  Result := TStringList.Create;
  Result.UseLocale := False;
  Result.CaseSensitive := True;
end;

procedure TCompiler.CollectAnnexB(Nodes: TList<TGocciaASTNode>; TopLex, Names: TStringList);
var I: Integer;
begin
  for I := 0 to Nodes.Count - 1 do AnnexBWalk(Nodes[I], TopLex, Names);   { AnnexBWalk counts the steps }
end;

procedure TCompiler.AnnexBWalkList(L: TList<TGocciaASTNode>; Encl, Names: TStringList);
var I: Integer;
begin
  { a list with no function declaration and no statement holding one has nothing to walk; the walk is out of line,
    as its string temporaries cost an exception frame per call }
  for I := 0 to L.Count - 1 do
  begin
    CountStep;
    if (L[I] <> nil) and (KindOf(AnnexBKinds, AnnexBClasses, L[I]) < Length(AnnexBClasses)) then
    begin
      AnnexBWalkListOf(L, Encl, Names);
      Exit;
    end;
  end;
end;

{ B.3.2.1 step 29 / B.3.2.2 / B.3.2.3: a FunctionDeclaration in a block qualifies when a var of its name there
  would raise no early error: no enclosing block (nor the top level) declares the name lexically, its own block
  only by function declarations }
procedure TCompiler.AnnexBWalkListOf(L: TList<TGocciaASTNode>; Encl, Names: TStringList);
var I: Integer; Lex, E2: TStringList; FD: TGocciaFunctionDeclaration;
begin
  Lex := NewNameList;
  E2 := NewNameList;
  try
    LexNamesOf(L, Lex);
    E2.AddStrings(Encl);
    E2.AddStrings(Lex);
    { the IndexOf calls below read lists as long as the source: a look at the limits at every statement }
    for I := 0 to L.Count - 1 do
      if L[I] is TGocciaFunctionDeclaration then
      begin
        CheckCompileLimitsNow;
        FD := TGocciaFunctionDeclaration(L[I]);
        E2.Add(FD.Name);
        if FD.FunctionExpression.IsGenerator or FD.FunctionExpression.IsAsync then Continue;
        { 10.2.11 web-compat steps: a function named arguments qualifies too unless a parameter has that name (TopLex
          holds the parameter names); it then shares the arguments object's binding, like a var arguments }
        if (Encl.IndexOf(FD.Name) >= 0) or (Lex.IndexOf(FD.Name) >= 0) then Continue;
        { B.3.2.3: in eval whose variable environment is global, skip block functions shadowing a global lexical }
        if (((FS.Parent = nil) and (Goal = 2)) or
            ((FS.Parent <> nil) and FS.Parent.IsEvalOuter and FS.Parent.GlobalVarEnv)) and
           (GLexIndexOf(FD.Name) >= 0) then Continue;
        if AnnexBFuncs = nil then AnnexBFuncs := TDictionary<Pointer, Boolean>.Create;
        AnnexBFuncs.AddOrSetValue(FD, True);
        if Names.IndexOf(FD.Name) < 0 then Names.AddObject(FD.Name, FD);
      end;
    for I := 0 to L.Count - 1 do AnnexBWalk(L[I], E2, Names);
  finally
    Lex.Free;
    E2.Free;
  end;
end;

{ Runs for every statement: a block, the common container, and a statement that holds none (a function declaration
  only counts in a list) are answered here, without AnnexBWalkInto's exception frame. }
procedure TCompiler.AnnexBWalk(N: TGocciaASTNode; Encl, Names: TStringList);
var K: Integer;
begin
  if N = nil then Exit;
  CountStep;
  K := KindOf(AnnexBKinds, AnnexBClasses, N);
  if K = ANNEXB_BLOCK then
  begin
    if TGocciaBlockStatement(N).NodeCount > 0 then
      AnnexBWalkList(TList<TGocciaASTNode>(TGocciaBlockStatement(N).Nodes), Encl, Names);
  end
  else if (K > ANNEXB_BLOCK) and (K < Length(AnnexBClasses)) then
    AnnexBWalkInto(N, Encl, Names);
end;

{ the statements of AnnexBClasses after the block }
procedure TCompiler.AnnexBWalkInto(N: TGocciaASTNode; Encl, Names: TStringList);
var L: TList<TGocciaASTNode>; E2: TStringList; I, K: Integer;
  procedure Clause(C: TGocciaASTNode);
  var One: TList<TGocciaASTNode>;
  begin
    if C is TGocciaFunctionDeclaration then
    begin
      { B.3.3: a function declaration as an if clause is one in a block of its own }
      One := TList<TGocciaASTNode>.Create;
      try
        One.Add(C);
        AnnexBWalkList(One, Encl, Names);
      finally
        One.Free;
      end;
    end
    else AnnexBWalk(C, Encl, Names);
  end;
begin
  if N is TGocciaIfStatement then
  begin
    Clause(TGocciaIfStatement(N).Consequent);
    if Assigned(TGocciaIfStatement(N).Alternate) then Clause(TGocciaIfStatement(N).Alternate);
  end
  else if (N is TGocciaForStatement) or (N is TGocciaForOfStatement) or (N is TGocciaForInStatement) then
  begin
    E2 := NewNameList;
    try
      E2.AddStrings(Encl);
      if N is TGocciaForStatement then
      begin
        L := TList<TGocciaASTNode>.Create;
        try
          if Assigned(TGocciaForStatement(N).Init) then L.Add(TGocciaForStatement(N).Init);
          LexNamesOf(L, E2);
        finally
          L.Free;
        end;
        AnnexBWalk(TGocciaForStatement(N).Body, E2, Names);
      end
      else if N is TGocciaForOfStatement then
      begin
        if not TGocciaForOfStatement(N).IsVar then
          if TGocciaForOfStatement(N).BindingName <> '' then E2.Add(TGocciaForOfStatement(N).BindingName)
          else PatternNames(TGocciaForOfStatement(N).BindingPattern, E2);
        AnnexBWalk(TGocciaForOfStatement(N).Body, E2, Names);
      end
      else
      begin
        if not TGocciaForInStatement(N).IsVar then
          if TGocciaForInStatement(N).BindingName <> '' then E2.Add(TGocciaForInStatement(N).BindingName)
          else PatternNames(TGocciaForInStatement(N).BindingPattern, E2);
        AnnexBWalk(TGocciaForInStatement(N).Body, E2, Names);
      end;
    finally
      E2.Free;
    end;
  end
  else if N is TGocciaWhileStatement then AnnexBWalk(TGocciaWhileStatement(N).Body, Encl, Names)
  else if N is TGocciaDoWhileStatement then AnnexBWalk(TGocciaDoWhileStatement(N).Body, Encl, Names)
  else if N is TGocciaWithStatement then AnnexBWalk(TGocciaWithStatement(N).Body, Encl, Names)
  else if N is TGocciaTryStatement then
  begin
    AnnexBWalk(TGocciaTryStatement(N).Block, Encl, Names);
    E2 := NewNameList;
    try
      E2.AddStrings(Encl);
      { B.3.4: a var may share a simple catch parameter's name, not a destructured one's }
      if Assigned(TGocciaTryStatement(N).CatchBindingPattern) then PatternNames(TGocciaTryStatement(N).CatchBindingPattern, E2);
      AnnexBWalk(TGocciaTryStatement(N).CatchBlock, E2, Names);
    finally
      E2.Free;
    end;
    AnnexBWalk(TGocciaTryStatement(N).FinallyBlock, Encl, Names);
  end
  else if N is TGocciaSwitchStatement then
  begin
    L := TList<TGocciaASTNode>.Create;
    try
      for I := 0 to TGocciaSwitchStatement(N).Cases.Count - 1 do
        for K := 0 to TGocciaSwitchStatement(N).Cases[I].Consequent.Count - 1 do
          L.Add(TGocciaSwitchStatement(N).Cases[I].Consequent[K]);
      AnnexBWalkList(L, Encl, Names);
    finally
      L.Free;
    end;
  end;
end;

{ B.3.2.1 step 29.a.ii.2 (and the global and eval forms): when the declaration is evaluated, the var binding
  gets the block binding's value }
procedure TCompiler.EmitAnnexBCopy(FD: TGocciaFunctionDeclaration);
var Src, J, U: Integer; F: TFuncState;
begin
  if not ResolveLocal(FS, FD.Name, Src) then Exit;
  J := FS.Scopes[0].Find(FD.Name);
  if J >= 0 then
  begin
    if FS.Scopes[0].Bindings[J].Reg <> Src then
    begin
      if FS.Scopes[0].Bindings[J].LType <> 0 then Emit(Ins(opCheckType, Src, 0, FS.Scopes[0].Bindings[J].LType));
      Emit(Ins(opMov, FS.Scopes[0].Bindings[J].Reg, Src, 0));
    end;
    Exit;
  end;
  { goal 4 in global code: B.3.2.3 calls SetMutableBinding on the global environment directly }
  if (FS.Parent <> nil) and FS.Parent.IsEvalOuter and FS.Parent.GlobalVarEnv and not FS.Tpl^.IsStrict then
  begin
    Emit(Ins(opSetGlobal, Src, 1, NewIC(FD.Name)));
    Exit;
  end;
  { goal 4: the var binding is the caller's own (under a catch binding: '%var N'), or one of its eval variable
    environment }
  if (FS.Parent <> nil) and FS.Parent.IsEvalOuter and StoreEvalVarBinding(FD.Name, Src) then Exit;
  if (FS.Parent <> nil) and FS.Parent.IsEvalOuter and (EvalVarEnv <> '') and
     ((EvalOuterFlags(FD.Name) < 0) or ((EvalOuterFlags(FD.Name) and efVarLevel) = 0)) then
  begin
    U := AllocReg;
    LoadIdentInternal(EvalVarEnv, U);
    Emit(Ins(opWithSet, U, Src, CheckedAtomConst(FD.Name, MAX_WITH_SET_CONST)));
    FreeTo(U);
    Exit;
  end;
  { goal 4: a function named arguments sets the caller's arguments binding (B.3.2.3, as for a var arguments) }
  if FD.Name = 'arguments' then
  begin
    F := FS;
    while (F <> nil) and F.IsArrow do F := F.Parent;
    if (F <> nil) and F.IsEvalOuter then
    begin
      U := ResolveUpval(FS, '%arguments');
      if U >= 0 then begin Emit(InsWithUpv(opSetUpv, Src, U)); Exit; end;
    end;
  end;
  U := ResolveUpval(FS, FD.Name);
  if U >= 0 then Emit(InsWithUpv(opSetUpv, Src, U))
  { B.3.2.2 and B.3.2.3 call SetMutableBinding on the global environment without resolving a reference }
  else if (FS.Parent = nil) and (Goal in [1, 2]) then Emit(Ins(opSetGlobal, Src, 1, NewIC(FD.Name)));
end;

{ a direct eval at the top level names the binding J of block scope I to the code it evaluates: any named one of a
  block. Of the top level's own scope, all of isolated code (goal 0: a strict direct eval's) and of a module, whose
  vars are registers too, the let, const and class declarations of non-strict global eval code, which that code
  keeps in an environment of its own (19.2.1.1), and none of a Script, whose declarations are global }
function TCompiler.TopLevelEvalSees(I, J: Integer): Boolean;
var N: UnicodeString;
begin
  N := FS.Scopes[I].Bindings[J].Name;
  if (N = '') or ((N[1] = '%') and (Copy(N, 1, 5) <> '%with')) then Exit(False);
  Result := (I > 0) or (Goal in [0, 3]) or ((Goal = 2) and FS.Scopes[0].Bindings[J].IsLexical);
end;

function TCompiler.TopLevelBlockBindings: Boolean;
var I, J: Integer;
begin
  for I := 0 to FS.ScopeCount - 1 do
    for J := 0 to FS.Scopes[I].Count - 1 do
      if TopLevelEvalSees(I, J) then Exit(True);
  Result := False;
end;

{ binding J of the block scope Sc is a function declaration's (HoistBlock declares it initialized) }
function IsBlockFunc(Sc: TScope; J: Integer): Boolean;
begin
  Result := (J >= Sc.CatchBindings) and not Sc.Bindings[J].IsLexical and not Sc.Bindings[J].IsFnName and not Sc.Bindings[J].IsParam and
    (Sc.Bindings[J].Name <> '') and (Sc.Bindings[J].Name[1] <> '%');
end;

{ the binding N of the current function's catch clause at block scope At hides one that an eval's var of the name
  conflicts with: a block's of the same function, or, in eval code that shares its caller's variable environment, the
  caller's. EvalDeclarationInstantiation goes on past the catch clause (B.3.4), so it meets that one }
function TCompiler.CatchHidesEvalConflict(const N: UnicodeString; At: Integer): Boolean;
var I, J: Integer; Sc: TScope;
begin
  for I := At - 1 downto Ord((FS.Parent = nil) and (Goal = 1)) do   { a Script's own scope is global }
  begin
    Sc := FS.Scopes[I];
    J := Sc.Find(N);
    if (J >= Sc.CatchBindings) and (J >= 0) and (Sc.Bindings[J].IsLexical or ((I > 0) and IsBlockFunc(Sc, J))) then Exit(True);
  end;
  Result := False;
  if (FS.Parent = nil) or not FS.Parent.IsEvalOuter or FS.Tpl^.IsStrict then Exit;
  Sc := FS.Parent.Scopes[0];
  J := Sc.Find(N);
  if J >= 0 then Result := (EvalDepth[Sc.Bindings[J].Reg] = 0) and ConflictsWithEvalVar(EvalFlags[Sc.Bindings[J].Reg]);
end;

function TCompiler.BuildEvalDescTop: UnicodeString;
var Seen: TStringList; I, J, Fl: Integer; Sc: TScope;
  procedure Add(const N: UnicodeString; Kind, Idx, Flags: Integer);
  begin
    Result := Result + N + #2 + IntToStr(Kind) + #2 + IntToStr(Idx) + #2 + IntToStr(Flags) + #2 + '0' + #1;
  end;
begin
  Result := '';
  Seen := NewNameList;
  try
    { 19.2.1.1 step 5.a: no new.target outside a function }
    Add('%nonewtarget', 0, 0, 0);
    { a module's top level: its imports, read through its cell table ('%modcells', a register of the module
      function), by slot }
    if (Goal = 3) and (ModImportNames <> nil) then
    begin
      J := FS.Scopes[0].Find('%modcells');
      if J >= 0 then
      begin
        MarkCaptured(FS, FS.Scopes[0].Bindings[J].Reg);
        Add('%modcells', 0, FS.Scopes[0].Bindings[J].Reg, efSameFunc or efInitialized or efConst);
        for I := 0 to ModImportNames.Count - 1 do
          Add('%modimport ' + IntToStr(I) + ' ' + ModImportNames[I], 0, 0, 0);
      end;
    end;
    for I := FS.ScopeCount - 1 downto 0 do
    begin
      Sc := FS.Scopes[I];
      for J := Sc.Count - 1 downto 0 do
      begin
        if not TopLevelEvalSees(I, J) or (Seen.IndexOf(Sc.Bindings[J].Name) >= 0) then Continue;
        Seen.Add(Sc.Bindings[J].Name);
        Fl := efSameFunc;
        if Sc.Bindings[J].IsConst then Fl := Fl or efConst;
        if Sc.Bindings[J].IsFnName then Fl := Fl or efFnName;
        if Sc.Bindings[J].IsLexical then
        begin
          Fl := Fl or efLexical;
          if Sc.Bindings[J].Initialized and not Sc.IsSwitch then Fl := Fl or efInitialized
          else if Sc.Bindings[J].HoleNop >= 0 then
            FS.Tpl^.Code[Sc.Bindings[J].HoleNop] := Ins(opLoadHole, Sc.Bindings[J].Reg, 0, 0);
        end
        else Fl := Fl or efInitialized;
        if J < Sc.CatchBindings then
          if CatchHidesEvalConflict(Sc.Bindings[J].Name, I) then Fl := Fl or efEvalConflict
          else Fl := Fl or efCatch;
        if not Sc.Bindings[J].IsLexical then
          if I = 0 then Fl := Fl or efVarLevel
          else if IsBlockFunc(Sc, J) then Fl := Fl or efEvalConflict;
        MarkCaptured(FS, Sc.Bindings[J].Reg);
        Add(Sc.Bindings[J].Name, 0, Sc.Bindings[J].Reg, Fl);
      end;
    end;
    { this (register 0): the global object of a Script and of global eval code }
    Add('%this', 0, 0, efSameFunc or efInitialized or efVarLevel);
    { a non-strict eval in global code uses the global environment as its variable environment (19.2.1.1, 19.2.1.3) }
    if not FS.Tpl^.IsStrict and (Goal in [1, 2]) then
      Add('%globalvar', 0, 0, 0);
  finally
    Seen.Free;
  end;
end;

{ 19.2.1.1 PerformEval for a direct eval in function code: every binding the call site sees, innermost first, as a
  local register of this function or one of its upvalues (resolving an outer binding captures it), with what
  EvalDeclarationInstantiation needs to know about it }
function TCompiler.BuildEvalDesc: UnicodeString;
var Seen: TStringList; I, J, K, U, Fl, D, VJ: Integer; F: TFuncState; Sc: TScope;
  procedure Add(const N: UnicodeString; Kind, Idx, Flags: Integer; Depth: Integer = 0);
  begin
    if Prof <> nil then Prof.Count(ccDirectEvalRecordProbes);
    Result := Result + N + #2 + IntToStr(Kind) + #2 + IntToStr(Idx) + #2 + IntToStr(Flags) + #2 + IntToStr(Depth) + #1;
  end;
begin
  Result := '';
  Seen := NewNameList;
  try
    { the nearest non-arrow function fills the registers eval code may read: home object, new.target, constructor }
    F := FS;
    while (F <> nil) and F.IsArrow do F := F.Parent;
    { a class field initializer or static block: its eval code may not contain arguments (19.2.1.1 step 5.b) }
    if (F <> nil) and F.NoArguments then
    begin
      Seen.Add('%noargs');
      Add('%noargs', 0, 0, 0);
    end;
    { an arrow at a Script's top level: its eval code may not contain new.target (19.2.1.1 step 5.a) }
    if NewTargetOutside then
    begin
      Seen.Add('%nonewtarget');
      Add('%nonewtarget', 0, 0, 0);
    end;
    { a derived constructor's this (or an arrow's in one): the eval code checks it before reading it }
    if InDerivedCtor then
    begin
      Seen.Add('%derivedthis');
      Add('%derivedthis', 0, 0, 0);
    end;
    { a direct eval inside a non-strict global direct eval shares the global variable environment; a nested
      function inside it has its own variable environment and must not inherit %globalvar }
    Seen.Add('%globalvar');
    if (FS.Parent <> nil) and FS.Parent.IsEvalOuter and FS.Parent.GlobalVarEnv and not FS.Tpl^.IsStrict then
      Add('%globalvar', 0, 0, 0);
    if (F <> nil) and not F.IsEvalOuter and (F.Parent <> nil) then
    begin
      if F.HomeReg >= 0 then F.HomeUsed := True;
      if F.NewTargetReg >= 0 then F.NewTargetUsed := True;
      if F.CtorReg >= 0 then F.CtorUsed := True;
      if F.ArgsReg >= 0 then F.ArgsUsed := True;
    end;
    { the arguments object: the function's own, or (in an arrow) the nearest non-arrow function's }
    if not FS.IsArrow and (FS.ArgsReg >= 0) then
    begin
      FS.ArgsUsed := True;
      if FS.Scopes[0].Find('arguments') < 0 then
      begin
        { as %arguments: a function the eval code declares has an arguments object of its own }
        Fl := efVarLevel or efInitialized;
        if InParamInit then Fl := Fl or efParamEnv
        { the arguments object is the parameters' (10.2.11 step 22.f): under the body's own variable environment an
          eval's var arguments is a new binding of that environment }
        else if FS.HasBodyEvalEnv then Fl := efInitialized or efParamBinding;
        Seen.Add('%arguments');
        Add('%arguments', 0, FS.ArgsReg, Fl);
      end;
    end;
    for I := FS.ScopeCount - 1 downto 0 do
    begin
      Sc := FS.Scopes[I];
      for J := Sc.Count - 1 downto 0 do
      begin
        if Seen.IndexOf(Sc.Bindings[J].Name) >= 0 then Continue;
        Seen.Add(Sc.Bindings[J].Name);
        { only a method has a home object (super) }
        if (Sc.Bindings[J].Name = '%home') and not (FS.Tpl^.IsMethod or FS.Tpl^.IsClassCtor) then Continue;
        Fl := efSameFunc;
        if Sc.Bindings[J].IsConst then Fl := Fl or efConst;
        if Sc.Bindings[J].IsFnName then Fl := Fl or efFnName;
        if Sc.Bindings[J].IsLexical then
        begin
          Fl := Fl or efLexical;
          if Sc.Bindings[J].Initialized and not Sc.IsSwitch then Fl := Fl or efInitialized
          else if Sc.Bindings[J].HoleNop >= 0 then
            FS.Tpl^.Code[Sc.Bindings[J].HoleNop] := Ins(opLoadHole, Sc.Bindings[J].Reg, 0, 0);
        end
        else Fl := Fl or efInitialized;
        if J < Sc.CatchBindings then
          if CatchHidesEvalConflict(Sc.Bindings[J].Name, I) then Fl := Fl or efEvalConflict
          else Fl := Fl or efCatch;
        if (I = 0) and not Sc.Bindings[J].IsLexical then
        begin
          Fl := Fl or efVarLevel;
          { the parameters, while their initializers run: a var of the eval may not share their names }
          if InParamInit and (Sc.Bindings[J].Name <> '') and (Sc.Bindings[J].Name[1] <> '%') then Fl := Fl or efParamEnv;
        end
        else if (I > 0) and IsBlockFunc(Sc, J) then Fl := Fl or efEvalConflict;
        { a parameter under the body's own variable environment: an eval in the body declares a new binding }
        if Sc.Bindings[J].IsParam and not InParamInit then Fl := (Fl and not efVarLevel) or efParamBinding;
        MarkCaptured(FS, Sc.Bindings[J].Reg);
        Add(Sc.Bindings[J].Name, 0, Sc.Bindings[J].Reg, Fl);
        { a catch binding over a var of the function (B.3.4): the eval's functions are that var's, as '%var N' }
        if (J < Sc.CatchBindings) and (I > 0) and (Sc.Bindings[J].Name <> '') and (Sc.Bindings[J].Name[1] <> '%') then
        begin
          VJ := FS.Scopes[0].Find(Sc.Bindings[J].Name);
          if (VJ >= 0) and not FS.Scopes[0].Bindings[VJ].IsLexical and (Seen.IndexOf('%var ' + Sc.Bindings[J].Name) < 0) then
          begin
            Seen.Add('%var ' + Sc.Bindings[J].Name);
            MarkCaptured(FS, FS.Scopes[0].Bindings[VJ].Reg);
            Add('%var ' + Sc.Bindings[J].Name, 0, FS.Scopes[0].Bindings[VJ].Reg, efSameFunc or efVarLevel or efInitialized);
          end;
        end;
      end;
    end;
    { the enclosing functions' bindings, as this function's upvalues; Depth: functions out from the caller }
    F := FS.Parent;
    D := 1;
    while F <> nil do
    begin
      for I := F.ScopeCount - 1 downto 0 do
      begin
        Sc := F.Scopes[I];
        { F.IsEvalOuter flattened the caller's scopes into Scopes[0] innermost first; keep that order }
        for K := 0 to Sc.Count - 1 do
        begin
          if F.IsEvalOuter then J := K else J := Sc.Count - 1 - K;
          if Seen.IndexOf(Sc.Bindings[J].Name) >= 0 then Continue;
          Seen.Add(Sc.Bindings[J].Name);
          if (Sc.Bindings[J].Name = '%home') and not F.IsEvalOuter and not (F.Tpl^.IsMethod or F.Tpl^.IsClassCtor) then Continue;
          if (Sc.Bindings[J].Name = '%arguments') and not F.IsEvalOuter then F.ArgsUsed := True;
          U := ResolveUpval(FS, Sc.Bindings[J].Name);
          if U < 0 then Continue;
          Fl := efInitialized;
          if Sc.Bindings[J].IsConst then Fl := Fl or efConst;
          if Sc.Bindings[J].IsFnName then Fl := Fl or efFnName;
          if Sc.Bindings[J].IsLexical then
          begin
            Fl := efLexical;
            if Sc.Bindings[J].IsConst then Fl := Fl or efConst;
            if Sc.Bindings[J].HoleNop >= 0 then F.Tpl^.Code[Sc.Bindings[J].HoleNop] := Ins(opLoadHole, Sc.Bindings[J].Reg, 0, 0);
          end;
          if Sc.Bindings[J].IsParam then Fl := Fl or efParamBinding;
          { eval code that shares its caller's variable environment (sloppy, at its top level): the caller's own
            bindings keep the flags the caller described them with, so a nested eval meets the same conflicts }
          if F.IsEvalOuter and (D = 1) and not FS.Tpl^.IsStrict and (EvalDepth[Sc.Bindings[J].Reg] = 0) then
            Fl := EvalFlags[Sc.Bindings[J].Reg];
          if F.IsEvalOuter then Add(Sc.Bindings[J].Name, 1, U, Fl, D - 1 + EvalDepth[Sc.Bindings[J].Reg])
          else Add(Sc.Bindings[J].Name, 1, U, Fl, D);
        end;
      end;
      F := F.Parent;
      Inc(D);
    end;
  finally
    Seen.Free;
  end;
end;

function TCompiler.StoreEvalVarBinding(const N: UnicodeString; R: Integer): Boolean;
var Fl, U: Integer;
begin
  Fl := EvalOuterFlags(N);
  Result := (Fl >= 0) and ((Fl and efCatch) <> 0);
  if not Result then Exit;
  if EvalOuterFlags('%var ' + N) >= 0 then
  begin
    U := ResolveUpval(FS, '%var ' + N);
    if U >= 0 then begin Emit(InsWithUpv(opSetUpv, R, U)); Exit; end;
  end;
  if EvalVarEnv = '' then Exit(False);
  U := AllocReg;
  LoadIdentInternal(EvalVarEnv, U);
  Emit(Ins(opWithSet, U, R, CheckedAtomConst(N, MAX_WITH_SET_CONST)));
  FreeTo(U);
end;

{ goal 4: the ef* flags of the caller's binding N, -1 when the caller has none }
function TCompiler.EvalOuterFlags(const N: UnicodeString): Integer;
var F: TFuncState; J: Integer;
begin
  Result := -1;
  F := FS;
  while (F <> nil) and not F.IsEvalOuter do F := F.Parent;
  if F = nil then Exit;
  J := F.Scopes[0].Find(N);
  if (J < 0) and (N = 'arguments') then J := F.Scopes[0].Find('%arguments');
  if J >= 0 then Result := EvalFlags[F.Scopes[0].Bindings[J].Reg];
end;

{ 19.2.1.4 EvalDeclarationInstantiation for goal 4 (the variable environment the caller's function): a var name
  that a lexical binding between the eval and that environment holds, or (in parameter initializers) a parameter or
  arguments, is a SyntaxError; one the function itself binds is that binding (no local of the eval code's own) }
procedure TCompiler.EvalDeclarations(Nodes: TList<TGocciaASTNode>; Names: TStringList; Strict: Boolean);
var I, Fl: Integer; All, VarOnly: TStringList; N: UnicodeString;
begin
  if Strict then Exit;   { strict eval code: its declarations stay its own }
  All := NewNameList;
  VarOnly := NewNameList;
  try
    for I := 0 to Nodes.Count - 1 do CollectVarNames(Nodes[I], VarOnly);
    for I := 0 to Names.Count - 1 do
    begin
      CountStep;
      All.AddObject(Names[I], Names.Objects[I]);
    end;
    for I := 0 to Nodes.Count - 1 do
    begin
      CountStep;
      { the cached form of an `is` test }
      if KindOf(AnnexBKinds, AnnexBClasses, Nodes[I]) = ANNEXB_FUNCTION then
        All.AddObject(TGocciaFunctionDeclaration(Nodes[I]).Name, Nodes[I]);
    end;
    EvalSkipLocal := NewNameList;
    for I := 0 to All.Count - 1 do
    begin
      { the IndexOf calls below read lists as long as the source: a look at the limits at every name }
      CheckCompileLimitsNow;
      N := All[I];
      Fl := EvalOuterFlags(N);
      if Fl < 0 then
      begin
        if EvalVarEnv <> '' then
        begin
          if Names.IndexOf(N) >= 0 then Names.Delete(Names.IndexOf(N));
          EvalSkipLocal.Add(N);
          if EvalEnvNames = nil then EvalEnvNames := NewNameList;
          if EvalEnvNames.IndexOf(N) < 0 then EvalEnvNames.Add(N);
        end;
        Continue;
      end;
      if (Fl and efParamEnv) <> 0 then
        RaiseNameEarlyError('Identifier ''' + N + ''' has already been declared', N, TGocciaASTNode(All.Objects[I]));
      { a catch binding over a var of the function (B.3.4): that var is the binding, no new one }
      if ((Fl and efCatch) <> 0) and (EvalOuterFlags('%var ' + N) >= 0) then
      begin
        if Names.IndexOf(N) >= 0 then Names.Delete(Names.IndexOf(N));
        EvalSkipLocal.Add(N);
        Continue;
      end;
      if ConflictsWithEvalVar(Fl) then
      begin
        { a B.3.2 function name only stays unhoisted }
        if (AnnexBFuncs <> nil) and (Names.IndexOf(N) >= 0) and (VarOnly.IndexOf(N) < 0) then
        begin
          Names.Delete(Names.IndexOf(N));
          Continue;
        end;
        RaiseNameEarlyError('Identifier ''' + N + ''' has already been declared', N, TGocciaASTNode(All.Objects[I]));
      end;
      if (Fl and efVarLevel) <> 0 then
      begin
        if Names.IndexOf(N) >= 0 then Names.Delete(Names.IndexOf(N));
        EvalSkipLocal.Add(N);
      end
      else if EvalVarEnv <> '' then
      begin
        { not the caller function's own: a binding of its eval variable environment }
        if Names.IndexOf(N) >= 0 then Names.Delete(Names.IndexOf(N));
        EvalSkipLocal.Add(N);
        if EvalEnvNames = nil then EvalEnvNames := NewNameList;
        if EvalEnvNames.IndexOf(N) < 0 then EvalEnvNames.Add(N);
      end;
    end;
  finally
    All.Free;
    VarOnly.Free;
  end;
end;

procedure TCompiler.CollectVarNames(N: TGocciaASTNode; Names: TStringList; Types: TVarTypes; Shadows: PVarShadow);
var K, I: Integer;
begin
  CountStep;
  if N = nil then Exit;
  K := KindOf(VarNameKinds, VarNameClasses, N);
  { a block, the common container, here: CollectVarNamesOf's string temporaries cost an exception frame per call }
  if K = VARNAME_BLOCK then
    for I := 0 to TGocciaBlockStatement(N).NodeCount - 1 do
      CollectVarNames(TGocciaBlockStatement(N).Nodes[I], Names, Types, Shadows)
  else if K < Length(VarNameClasses) then
    CollectVarNamesOf(N, Names, Types, Shadows);
end;

procedure TCompiler.CollectVarNamesOf(N: TGocciaASTNode; Names: TStringList; Types: TVarTypes; Shadows: PVarShadow);
var I, K: Integer; VD: TGocciaVariableDeclaration; CatchShadow: TVarShadow;
  procedure AddVarType(const V: TGocciaVariableInfo);
  var Shadow: PVarShadow; Code: Integer;
  begin
    if Types = nil then Exit;
    Code := StrictTypeCode(V.TypeAnnotation, V.Initializer);
    Shadow := Shadows;
    while Shadow <> nil do
    begin
      if Shadow^.Statement.CatchParam = V.Name then
      begin
        { the innermost catch parameter of the name is the binding the var's initializer stores into }
        if Code <> 0 then
        begin
          if CatchVarTypes = nil then CatchVarTypes := TCatchVarTypes.Create;
          CatchVarTypes.TryAdd(Shadow^.Statement, Code);
        end;
        Exit;
      end;
      Shadow := Shadow^.Parent;
    end;
    if Code <> 0 then Types.TryAdd(V.Name, Code);
  end;

  procedure AddPatternNames(P: TGocciaDestructuringPattern);
  var K: Integer;
  begin
    if (P = nil) or (Names = nil) then Exit;
    CountStep;
    if P is TGocciaIdentifierDestructuringPattern then Names.AddObject(TGocciaIdentifierDestructuringPattern(P).Name, P)
    else if P is TGocciaAssignmentDestructuringPattern then AddPatternNames(TGocciaAssignmentDestructuringPattern(P).Left)
    else if P is TGocciaRestDestructuringPattern then AddPatternNames(TGocciaRestDestructuringPattern(P).Argument)
    else if P is TGocciaArrayDestructuringPattern then
    begin
      for K := 0 to TGocciaArrayDestructuringPattern(P).Elements.Count - 1 do
        AddPatternNames(TGocciaArrayDestructuringPattern(P).Elements[K]);
    end
    else if P is TGocciaObjectDestructuringPattern then
      for K := 0 to TGocciaObjectDestructuringPattern(P).Properties.Count - 1 do
        AddPatternNames(TGocciaObjectDestructuringPattern(P).Properties[K].Pattern);
  end;
begin
  if N = nil then Exit;
  { CollectVarNames walks a block itself }
  if N is TGocciaVariableDeclaration then
  begin
    VD := TGocciaVariableDeclaration(N);
    if VD.IsVar then
      for I := 0 to High(VD.Variables) do
        if VD.Variables[I].IsPattern then AddPatternNames(VD.Variables[I].Pattern)
        else
        begin
          if Names <> nil then Names.AddObject(VD.Variables[I].Name, VD);
          AddVarType(VD.Variables[I]);
        end;
  end
  else if N is TGocciaDestructuringDeclaration then
  begin
    if TGocciaDestructuringDeclaration(N).IsVar then AddPatternNames(TGocciaDestructuringDeclaration(N).Pattern);
  end
  else if N is TGocciaIfStatement then
  begin
    CollectVarNames(TGocciaIfStatement(N).Consequent, Names, Types, Shadows);
    CollectVarNames(TGocciaIfStatement(N).Alternate, Names, Types, Shadows);
  end
  else if N is TGocciaForStatement then
  begin
    CollectVarNames(TGocciaForStatement(N).Init, Names, Types, Shadows);
    CollectVarNames(TGocciaForStatement(N).Body, Names, Types, Shadows);
  end
  else if N is TGocciaWhileStatement then CollectVarNames(TGocciaWhileStatement(N).Body, Names, Types, Shadows)
  else if N is TGocciaDoWhileStatement then CollectVarNames(TGocciaDoWhileStatement(N).Body, Names, Types, Shadows)
  else if N is TGocciaForOfStatement then
  begin
    if TGocciaForOfStatement(N).IsVar then
    begin
      if TGocciaForOfStatement(N).BindingName <> '' then begin if Names <> nil then Names.AddObject(TGocciaForOfStatement(N).BindingName, N); end
      else AddPatternNames(TGocciaForOfStatement(N).BindingPattern);
    end;
    CollectVarNames(TGocciaForOfStatement(N).Body, Names, Types, Shadows);
  end
  else if N is TGocciaForInStatement then
  begin
    if TGocciaForInStatement(N).IsVar then
    begin
      if TGocciaForInStatement(N).BindingName <> '' then begin if Names <> nil then Names.AddObject(TGocciaForInStatement(N).BindingName, N); end
      else AddPatternNames(TGocciaForInStatement(N).BindingPattern);
    end;
    CollectVarNames(TGocciaForInStatement(N).Body, Names, Types, Shadows);
  end
  else if N is TGocciaTryStatement then
  begin
    CollectVarNames(TGocciaTryStatement(N).Block, Names, Types, Shadows);
    if (Types <> nil) and (TGocciaTryStatement(N).CatchParam <> '') then
    begin
      { Annex B.3.4: a same-named var initializer in a simple catch stores into the catch parameter. }
      CatchShadow.Statement := TGocciaTryStatement(N);
      CatchShadow.Parent := Shadows;
      CollectVarNames(TGocciaTryStatement(N).CatchBlock, Names, Types, @CatchShadow);
    end
    else
      CollectVarNames(TGocciaTryStatement(N).CatchBlock, Names, Types, Shadows);
    CollectVarNames(TGocciaTryStatement(N).FinallyBlock, Names, Types, Shadows);
  end
  else if N is TGocciaSwitchStatement then
  begin
    for I := 0 to TGocciaSwitchStatement(N).Cases.Count - 1 do
      for K := 0 to TGocciaSwitchStatement(N).Cases[I].Consequent.Count - 1 do
        CollectVarNames(TGocciaSwitchStatement(N).Cases[I].Consequent[K], Names, Types, Shadows);
  end
  else if N is TGocciaWithStatement then CollectVarNames(TGocciaWithStatement(N).Body, Names, Types, Shadows);
end;

procedure TCompiler.DeclarePatternNames(P: TGocciaDestructuringPattern; IsConst: Boolean);
var K: Integer;
begin
  if P = nil then Exit;
  CountStep;
  if P is TGocciaIdentifierDestructuringPattern then DeclareLocal(TGocciaIdentifierDestructuringPattern(P).Name, IsConst, P)
  else if P is TGocciaAssignmentDestructuringPattern then DeclarePatternNames(TGocciaAssignmentDestructuringPattern(P).Left, IsConst)
  else if P is TGocciaRestDestructuringPattern then DeclarePatternNames(TGocciaRestDestructuringPattern(P).Argument, IsConst)
  else if P is TGocciaArrayDestructuringPattern then
  begin
    for K := 0 to TGocciaArrayDestructuringPattern(P).Elements.Count - 1 do
      DeclarePatternNames(TGocciaArrayDestructuringPattern(P).Elements[K], IsConst);
  end
  else if P is TGocciaObjectDestructuringPattern then
    for K := 0 to TGocciaObjectDestructuringPattern(P).Properties.Count - 1 do
      DeclarePatternNames(TGocciaObjectDestructuringPattern(P).Properties[K].Pattern, IsConst);
end;

{ declare the block's lexical names up front, so closures created earlier in the block resolve them,
  and create hoisted function declarations first }
threadvar
  { thread-owned: what holds of a Pascal class, whichever engine asks }
  HoistMaskCache: TClassMaskCache;
const
  HoistMaskClasses: array[0..8] of TClass = (
    TGocciaVariableDeclaration,
    TGocciaDestructuringDeclaration,
    TGocciaClassDeclaration,
    TGocciaFunctionDeclaration,
    TGocciaUsingDeclaration,
    TGocciaEnumDeclaration,
    TGocciaExportDefaultDeclaration,
    TGocciaNamespaceDeclaration,
    TGocciaExportNamespaceDeclaration);

{ the namespace X declares, given its HoistMaskClasses mask: itself, the one an export wraps, or nil }
function NamespaceOfMask(X: TGocciaASTNode; Mask: Cardinal): TGocciaNamespaceDeclaration; inline;
begin
  if (Mask and Cardinal(128)) <> 0 then Result := TGocciaNamespaceDeclaration(X)
  else if (Mask and Cardinal(256)) <> 0 then Result := TGocciaExportNamespaceDeclaration(X).Declaration
  else Result := nil;
end;

procedure TCompiler.HoistBlock(L: TList<TGocciaASTNode>);
var I: Integer; N: TGocciaASTNode; VD: TGocciaVariableDeclaration; K: Integer; FD: TGocciaFunctionDeclaration;
  T: PFuncTemplate; R, Tmp, Steps: Integer; HoistMask: Cardinal; NsD: TGocciaNamespaceDeclaration;
begin
  Steps := COMPILE_LIMIT_STEPS;
  MarkNamespaceBindings(L);
  for I := 0 to L.Count - 1 do
  begin
    ListStep(Steps);
    N := L[I];
    HoistMask := ClassMaskOf(HoistMaskCache, HoistMaskClasses, N);
    DeclaringLexical := (HoistMask and Cardinal(7 or 16)) <> 0;
    if (((HoistMask and Cardinal(1)) <> 0)) and not TGocciaVariableDeclaration(N).IsVar then
    begin
      VD := TGocciaVariableDeclaration(N);
      for K := 0 to High(VD.Variables) do
        if VD.Variables[K].IsPattern then DeclarePatternNames(VD.Variables[K].Pattern, VD.IsConst)
        else
        begin
          DeclareLocal(VD.Variables[K].Name, VD.IsConst, N);
          if ProfileStrictTypes then
            SetBindingType(VD.Variables[K].Name,
              StrictTypeCode(VD.Variables[K].TypeAnnotation, VD.Variables[K].Initializer));
        end;
    end
    else if (((HoistMask and Cardinal(2)) <> 0)) and not TGocciaDestructuringDeclaration(N).IsVar then
      DeclarePatternNames(TGocciaDestructuringDeclaration(N).Pattern, TGocciaDestructuringDeclaration(N).IsConst)
    else if ((HoistMask and Cardinal(4)) <> 0) then
      DeclareLocal(TGocciaClassDeclaration(N).ClassDefinition.Name, False, N)
    else if ((HoistMask and Cardinal(32)) <> 0) then
    begin
      { an enum declaration: a lexical binding, uninitialized until the declaration runs }
      DeclaringLexical := True;
      DeclareLocal(TGocciaEnumDeclaration(N).Name, False, N);
    end
    else if ((HoistMask and Cardinal(64)) <> 0) and TGocciaExportDefaultDeclaration(N).IsDirectDeclaration and
            (TGocciaExportDefaultDeclaration(N).Expression is TGocciaClassExpression) then
    begin
      { a default export that declares a named class: a lexical binding of the module (16.2.3.7) from the start,
        so the module's hoisted functions capture it }
      DeclaringLexical := True;
      DeclareLocal(TGocciaExportDefaultDeclaration(N).LocalName, False, N);
    end
    else if ((HoistMask and Cardinal(16)) <> 0) then
    begin
      { using and await using bindings: const, uninitialized until their declaration runs }
      for K := 0 to High(TGocciaUsingDeclaration(N).Variables) do
        DeclareLocal(TGocciaUsingDeclaration(N).Variables[K].Name, True, N);
    end
    else if ((HoistMask and Cardinal(8)) <> 0) and not GlobalTop and
            ((EvalSkipLocal = nil) or (EvalSkipLocal.IndexOf(TGocciaFunctionDeclaration(N).Name) < 0)) then
      DeclareLocal(TGocciaFunctionDeclaration(N).Name, False, N)
    else
    begin
      { a namespace that does not merge: a lexical binding (let, as tsc's var N is assigned), uninitialized until
        the declaration runs }
      NsD := NamespaceOfMask(N, HoistMask);
      if (NsD <> nil) and NsD.IsInstantiated and NsD.DeclaresBinding then
      begin
        DeclaringLexical := True;
        DeclareLocal(NsD.Name, False, N);
      end;
    end;
  end;
  DeclaringLexical := False;
  for I := 0 to L.Count - 1 do
  begin
    ListStep(Steps);
    N := L[I];
    HoistMask := ClassMaskOf(HoistMaskCache, HoistMaskClasses, N);
    if ((HoistMask and Cardinal(8)) <> 0) then
    begin
      FD := TGocciaFunctionDeclaration(N);
      PendingStrict := Ord(FD.FunctionExpression.ParsedInStrictMode);
      NextSloppyEval := deuSloppyDirectEval in FD.FunctionExpression.DirectEvalUsage;
      if CompileCoverage then CovFunctionNote(FD.Span, -1, FD.Name);
      T := ProfAt(FD.FunctionExpression).Returning(FD.FunctionExpression.ReturnType).CompileFunction(FD.Name, FD.FunctionExpression.Parameters, FD.FunctionExpression.Body, False, False, False,
        False, FD.FunctionExpression.IsGenerator, FD.FunctionExpression.IsAsync);
      T^.SourceRange := FD.FunctionExpression.SourceRange;
      if GlobalTop then
      begin
        { 16.1.7 step 16 / 19.2.1.3 step 17.c.i: CreateGlobalFunctionBinding, in declaration order (the last one wins) }
        R := FS.FreeReg; AllocReg;
        EmitClosure(R, T);
        Emit(Ins(opDefGlobalFunc, R, Ord(Goal <> 1), AtomConst(FD.Name)));
        FreeTo(R);
        Continue;
      end;
      if not ResolveLocal(FS, FD.Name, R) then
      begin
        { goal 4: a direct eval's function bound in its caller's variable environment (19.2.1.3 step 17.d:
          SetMutableBinding or a new binding on varEnv directly, bypassing with objects): the caller's var (also under a catch
          binding of the same name, B.3.4 '%var N') or its eval variable environment }
        R := FS.FreeReg; AllocReg;
        EmitClosure(R, T);
        if not StoreEvalVarBinding(FD.Name, R) then
        begin
          if (EvalVarEnv <> '') and ((EvalOuterFlags(FD.Name) < 0) or ((EvalOuterFlags(FD.Name) and efVarLevel) = 0)) then
          begin
            Tmp := AllocReg;
            LoadIdentInternal(EvalVarEnv, Tmp);
            Emit(Ins(opWithSet, Tmp, R, CheckedAtomConst(FD.Name, MAX_WITH_SET_CONST)));
            FreeTo(Tmp);
          end
          else StoreIdentStatic(FD.Name, R, True);
        end;
        FreeTo(R);
        Continue;
      end;
      NoteWrite(FD.Name);
      if BindingType(FD.Name) <> 0 then
      begin
        { strict-types: a function declaration that shares a typed parameter's binding (10.2.11 step 29) is a
          store into it, checked first, so code compiled against the type never sees the function }
        Tmp := FS.FreeReg; AllocReg;
        EmitClosure(Tmp, T);
        Emit(Ins(opCheckType, Tmp, 0, BindingType(FD.Name)));
        Emit(Ins(opMov, R, Tmp, 0));
        FreeTo(Tmp);
      end
      else
        EmitClosure(R, T);
    end;
  end;
end;

{ The declarations of a Script's top level (Goal 1) or of non-strict global eval code (Goal 2), recorded on
  the template for opDeclGlobals (ES2026 16.1.7 GlobalDeclarationInstantiation, 19.2.1.3), which runs first.
  var and function names are bindings of the global object; a Script's let, const and class stay registers of
  its frame, whose cells opMakeGLex publishes as global lexical bindings, so its own code keeps register
  access. Function objects are created and bound by HoistBlock (GlobalTop). }
procedure TCompiler.DeclareGlobals(T: PFuncTemplate; Nodes: TList<TGocciaASTNode>; VarNames: TStringList;
  VarTypes: TVarTypes);
var I, K: Integer; N: TGocciaASTNode; Funcs, Typed: TStringList; VD: TGocciaVariableDeclaration; VarType: Byte;
  procedure AddLex(const Name: UnicodeString; IsConst: Boolean; TypeCode: Integer = 0);
  begin
    SetLength(T^.GdiLex, Length(T^.GdiLex) + 1);
    T^.GdiLex[High(T^.GdiLex)] := KeptAtom(Name);
    SetLength(T^.GdiLexConst, Length(T^.GdiLexConst) + 1);
    T^.GdiLexConst[High(T^.GdiLexConst)] := IsConst;
    { strict-types: the binding's type goes with its cell, so a store from code compiled apart from it (another
      Script, a Function body) is checked too (GLexSet) }
    if ProfileStrictTypes then
    begin
      SetLength(T^.GdiLexTypes, Length(T^.GdiLex));
      T^.GdiLexTypes[High(T^.GdiLexTypes)] := TypeCode;
    end;
  end;
  procedure AddPatternLex(P: TGocciaDestructuringPattern; IsConst: Boolean);
  var K: Integer;
  begin
    if P = nil then Exit;
    CountStep;
    if P is TGocciaIdentifierDestructuringPattern then AddLex(TGocciaIdentifierDestructuringPattern(P).Name, IsConst)
    else if P is TGocciaAssignmentDestructuringPattern then AddPatternLex(TGocciaAssignmentDestructuringPattern(P).Left, IsConst)
    else if P is TGocciaRestDestructuringPattern then AddPatternLex(TGocciaRestDestructuringPattern(P).Argument, IsConst)
    else if P is TGocciaArrayDestructuringPattern then
    begin
      for K := 0 to TGocciaArrayDestructuringPattern(P).Elements.Count - 1 do
        AddPatternLex(TGocciaArrayDestructuringPattern(P).Elements[K], IsConst);
    end
    else if P is TGocciaObjectDestructuringPattern then
      for K := 0 to TGocciaObjectDestructuringPattern(P).Properties.Count - 1 do
        AddPatternLex(TGocciaObjectDestructuringPattern(P).Properties[K].Pattern, IsConst);
  end;
begin
  if Goal = 1 then T^.GdiKind := 1 else T^.GdiKind := 2;
  Typed := nil;
  Funcs := TStringList.Create;
  try
    Funcs.UseLocale := False;   { exact code-unit order: a locale collation equates distinct names }
    Funcs.Sorted := True;
    Funcs.Duplicates := dupIgnore;
    Funcs.CaseSensitive := True;
    MarkNamespaceBindings(Nodes);
    for I := 0 to Nodes.Count - 1 do
    begin
      CountStep;
      N := Nodes[I];
      { the cached form of an `is` test }
      if KindOf(AnnexBKinds, AnnexBClasses, N) = ANNEXB_FUNCTION then
      begin
        if Funcs.IndexOf(TGocciaFunctionDeclaration(N).Name) < 0 then
        begin
          Funcs.Add(TGocciaFunctionDeclaration(N).Name);
          SetLength(T^.GdiFuncs, Length(T^.GdiFuncs) + 1);
          T^.GdiFuncs[High(T^.GdiFuncs)] := KeptAtom(TGocciaFunctionDeclaration(N).Name);
        end;
      end
      else if Goal = 1 then
      begin
        if (N is TGocciaVariableDeclaration) and not TGocciaVariableDeclaration(N).IsVar then
        begin
          VD := TGocciaVariableDeclaration(N);
          for K := 0 to High(VD.Variables) do
            if VD.Variables[K].IsPattern then AddPatternLex(VD.Variables[K].Pattern, VD.IsConst)
            else AddLex(VD.Variables[K].Name, VD.IsConst,
              StrictTypeCode(VD.Variables[K].TypeAnnotation, VD.Variables[K].Initializer));
        end
        else if (N is TGocciaDestructuringDeclaration) and not TGocciaDestructuringDeclaration(N).IsVar then
          AddPatternLex(TGocciaDestructuringDeclaration(N).Pattern, TGocciaDestructuringDeclaration(N).IsConst)
        else if N is TGocciaClassDeclaration then
          AddLex(TGocciaClassDeclaration(N).ClassDefinition.Name, False)
        else if N is TGocciaEnumDeclaration then
          AddLex(TGocciaEnumDeclaration(N).Name, False)
        else if (N is TGocciaNamespaceDeclaration) and TGocciaNamespaceDeclaration(N).IsInstantiated and
                TGocciaNamespaceDeclaration(N).DeclaresBinding then
          AddLex(TGocciaNamespaceDeclaration(N).Name, False);
      end;
    end;
    { strict-types: each typed var (one named like a function too) tags the global object's property with its
      type, so every write of it is checked, whichever code makes it (GlobalTypeOK) }
    if VarTypes <> nil then
    begin
      Typed := TStringList.Create;
      Typed.UseLocale := False;
      Typed.Sorted := True;
      Typed.Duplicates := dupIgnore;
      Typed.CaseSensitive := True;
      for I := 0 to VarNames.Count - 1 do
      begin
        CountStep;
        if (Typed.IndexOf(VarNames[I]) < 0) and VarTypes.TryGetValue(VarNames[I], VarType) then
        begin
          Typed.Add(VarNames[I]);
          SetLength(T^.GdiTypedVars, Length(T^.GdiTypedVars) + 1);
          T^.GdiTypedVars[High(T^.GdiTypedVars)] := KeptAtom(VarNames[I]);
          SetLength(T^.GdiTypedVarCodes, Length(T^.GdiTypedVars));
          T^.GdiTypedVarCodes[High(T^.GdiTypedVarCodes)] := VarType;
        end;
      end;
    end;
    for I := 0 to VarNames.Count - 1 do
    begin
      CountStep;
      if Funcs.IndexOf(VarNames[I]) < 0 then
      begin
        Funcs.Add(VarNames[I]);   { also dedupes the var names }
        SetLength(T^.GdiVars, Length(T^.GdiVars) + 1);
        T^.GdiVars[High(T^.GdiVars)] := KeptAtom(VarNames[I]);
      end;
    end;
  finally
    Funcs.Free;
    Typed.Free;
  end;
  Emit(Ins(opDeclGlobals, 0, 0, 0));
end;

procedure TCompiler.HoistFunctionsIn(Nodes: array of TGocciaASTNode);
begin
end;

{ ---------------- statements ---------------- }

procedure TCompiler.StmtNodes(L: TList<TGocciaASTNode>);
var I, Steps: Integer;
begin
  Steps := COMPILE_LIMIT_STEPS;
  for I := 0 to L.Count - 1 do
  begin
    ListStep(Steps);
    { HoistMaskClasses' TGocciaUsingDeclaration, looked up in a cache by class, in place of an `is` test }
    if (ClassMaskOf(HoistMaskCache, HoistMaskClasses, L[I]) and Cardinal(16)) <> 0 then
    begin
      CompileUsingList(L, nil, True);
      Exit;
    end;
  end;
  for I := 0 to L.Count - 1 do
  begin
    Stmt(L[I]);
    if FS.ClearTemps and (FS.Tpl^.MaxRegs > FS.FreeReg) then
      Emit(Ins(opClose, FS.FreeReg, FS.Tpl^.MaxRegs, 0));
  end;
end;

procedure TCompiler.StmtList(L: TObjectList<TGocciaASTNode>);
var I, Steps: Integer;
begin
  Steps := COMPILE_LIMIT_STEPS;
  for I := 0 to L.Count - 1 do
  begin
    ListStep(Steps);
    if L[I] is TGocciaUsingDeclaration then begin CompileUsingList(TList<TGocciaASTNode>(L), nil); Exit; end;
  end;
  for I := 0 to L.Count - 1 do Stmt(L[I]);
end;

procedure TCompiler.StmtList(L: TObjectList<TGocciaStatement>);
var I, Steps: Integer;
begin
  Steps := COMPILE_LIMIT_STEPS;
  for I := 0 to L.Count - 1 do
  begin
    ListStep(Steps);
    if L[I] is TGocciaUsingDeclaration then begin CompileUsingList(nil, L); Exit; end;
  end;
  for I := 0 to L.Count - 1 do Stmt(L[I]);
end;

function TCompiler.NewICKey(Key: PStr): Integer;
begin
  Result := NewICSlot;
  FS.Tpl^.ICs[Result].Key := Key;
end;

{ DisposeResources of a using block (ES2027 draft §7.5.4): the helpers (Goccia.Disposal, prelude/disposal.js) dispose
  the capability's resources in reverse order; ExcReg >= 0 is the block's exception (rethrown, or wrapped in
  SuppressedErrors), -1 a normal completion. For await using, the algorithm's Awaits are this function's own: the
  helpers run it in steps (start, step until it returns false, end), and each value a step hands back is awaited
  here, a rejection passed to fail, so every Await takes one job as the algorithm's does }
procedure TCompiler.EmitUsingDispose(Cap: Integer; Async: Boolean; ExcReg: Integer);
var B, Skip, H, St, E, Top, JDone, TryPC: Integer;

  { B := H.Name, B + 1 := H: the window of a call of one of the helpers }
  procedure HelperCall(const Name: UnicodeString);
  begin
    Emit(Ins(opGetProp, B, H, NewIC(Name)));
    Emit(Ins(opMov, B + 1, H, 0));
  end;

begin
  if not Async then
  begin
    B := AllocRegs(5);
    Emit(Ins(opGetGlobal, B, 0, NewICKey(UsingKey(1))));
    Emit(Ins(opLoadUndef, B + 1, 0, 0));
    Emit(Ins(opMov, B + 2, Cap, 0));
    if ExcReg >= 0 then
    begin
      Emit(Ins(opMov, B + 3, ExcReg, 0));
      Emit(Ins(opLoadTrue, B + 4, 0, 0));
    end
    else
    begin
      Emit(Ins(opLoadUndef, B + 3, 0, 0));
      Emit(Ins(opLoadFalse, B + 4, 0, 0));
    end;
    Emit(Ins(opCall, B, 3, 0));
    FreeTo(B);
    Exit;
  end;
  { DisposeResources awaits only for resources it disposes: an await using never reached adds none, and the block
    then completes without a tick (its capability empty: no call; a throw completion in flight is rethrown by the
    caller, ExcReg) }
  B := AllocReg;
  Emit(Ins(opGetLength, B, Cap, NewIC('length')));
  Skip := EmitJ(opJF, B, 0);
  FreeTo(B);
  H := AllocReg;
  Emit(Ins(opGetGlobal, H, 0, NewICKey(UsingKey(2))));
  St := AllocReg;
  E := AllocReg;
  { St := H.start(Cap, exception, has exception) }
  B := AllocRegs(5);
  HelperCall('start');
  Emit(Ins(opMov, B + 2, Cap, 0));
  if ExcReg >= 0 then
  begin
    Emit(Ins(opMov, B + 3, ExcReg, 0));
    Emit(Ins(opLoadTrue, B + 4, 0, 0));
  end
  else
  begin
    Emit(Ins(opLoadUndef, B + 3, 0, 0));
    Emit(Ins(opLoadFalse, B + 4, 0, 0));
  end;
  Emit(Ins(opCall, B, 3, 0));
  Emit(Ins(opMov, St, B, 0));
  FreeTo(B);
  { while H.step(St): await St.v, a rejection to H.fail(St, e) }
  Top := Here;
  B := AllocRegs(3);
  HelperCall('step');
  Emit(Ins(opMov, B + 2, St, 0));
  Emit(Ins(opCall, B, 1, 0));
  JDone := EmitJ(opJF, B, 0);
  FreeTo(B);
  B := AllocReg;
  Emit(Ins(opGetProp, B, St, NewIC('v')));
  TryPC := Emit(Ins(opTry, E, 0, 0));
  Emit(Ins(opAwait, B, B, 0));
  Emit(Ins(opEndTry, 0, 0, 0));
  FreeTo(B);
  PatchTo(EmitJ(opJmp, 0, 0), Top);
  PatchHere(TryPC);
  B := AllocRegs(4);
  HelperCall('fail');
  Emit(Ins(opMov, B + 2, St, 0));
  Emit(Ins(opMov, B + 3, E, 0));
  Emit(Ins(opCall, B, 2, 0));
  FreeTo(B);
  PatchTo(EmitJ(opJmp, 0, 0), Top);
  { H.end(St): the algorithm's completion }
  PatchHere(JDone);
  B := AllocRegs(3);
  HelperCall('end');
  Emit(Ins(opMov, B + 2, St, 0));
  Emit(Ins(opCall, B, 1, 0));
  FreeTo(H);
  PatchHere(Skip);
end;

{ a statement list with using declarations (14.2.2 BlockDeclarationInstantiation + DisposeResources): its body
  runs in a finally-kind try whose capability every exit disposes }
procedure TCompiler.CompileUsingList(L: TList<TGocciaASTNode>; Stmts: TObjectList<TGocciaStatement>; Body: Boolean);
var Cap, ExcReg, Outer, J, I, SavedCap: Integer; Async: Boolean; UsingNode: TGocciaASTNode;
begin
  { 16.1.1 / 19.2.1.1: using is a SyntaxError at the top level of a Script or of eval code (modules allow it) }
  if Body and ((FS.Parent = nil) or FS.Parent.IsEvalOuter) and ((Goal in [1, 2]) or IsEvalCode) then
  begin
    UsingNode := nil;
    if Assigned(L) then
    begin
      for I := 0 to L.Count - 1 do
        if L[I] is TGocciaUsingDeclaration then begin UsingNode := L[I]; Break; end;
    end
    else
      for I := 0 to Stmts.Count - 1 do
        if Stmts[I] is TGocciaUsingDeclaration then begin UsingNode := Stmts[I]; Break; end;
    RaiseEarlyError('Using declarations are not allowed at the top level of a script', UsingNode);
  end;
  Async := False;
  if Assigned(L) then
  begin
    for I := 0 to L.Count - 1 do
      if (L[I] is TGocciaUsingDeclaration) and TGocciaUsingDeclaration(L[I]).IsAwait then Async := True;
  end
  else
    for I := 0 to Stmts.Count - 1 do
      if (Stmts[I] is TGocciaUsingDeclaration) and TGocciaUsingDeclaration(Stmts[I]).IsAwait then Async := True;
  Cap := AllocReg;
  ExcReg := AllocReg;
  Emit(Ins(opNewArr, Cap, 0, 0));
  if FS.TryCount >= Length(FS.Tries) then SetLength(FS.Tries, FS.TryCount * 2 + 4);
  FS.Tries[FS.TryCount].Block := nil;
  FS.Tries[FS.TryCount].IterReg := -1;
  FS.Tries[FS.TryCount].UsingCap := Cap;
  FS.Tries[FS.TryCount].UsingAsync := Async;
  FS.Tries[FS.TryCount].ScopeDepth := FS.ScopeCount;
  Inc(FS.TryCount);
  Outer := Emit(Ins(opTry, ExcReg, 1, 0));
  SavedCap := FS.UsingCapReg;
  FS.UsingCapReg := Cap;
  if Assigned(L) then
    for I := 0 to L.Count - 1 do Stmt(L[I])
  else
    for I := 0 to Stmts.Count - 1 do Stmt(Stmts[I]);
  FS.UsingCapReg := SavedCap;
  Dec(FS.TryCount);
  Emit(Ins(opEndTry, 0, 0, 0));
  EmitUsingDispose(Cap, Async, -1);
  J := EmitJ(opJmp, 0, 0);
  PatchHere(Outer);
  EmitUsingDispose(Cap, Async, ExcReg);
  Emit(Ins(opThrow, ExcReg, 0, 0));
  PatchHere(J);
  FreeTo(Cap);
end;

{ 14.3.1 using / await using: each binding is const; its value joins the block's capability
  (AddDisposableResource) }
{ an enum declaration (TC39 proposal-enum, as GocciaScript has it), as the proposal's desugaring makes it: the enum
  object is made first, with a null prototype, and the enum's name refers to it in the body, so an initializer that
  names the enum or keeps a reference to it has the enum itself ("much like a class"). Each member is defined on it in
  turn with opDefEnumMember, the desugaring's Object.defineProperty: an own data property whatever its name and
  whatever Object.prototype holds (__proto__, a setter there), enumerable but neither writable nor configurable from
  that moment, so a later initializer cannot assign, delete or redefine it, and a define over a property an
  initializer made in its place throws a TypeError where Object.defineProperty with that descriptor would (a
  non-configurable accessor, non-enumerable property or read-only property of another value), as does a define that
  has to add the name once the object is frozen, sealed or not extensible. The object stays extensible until the end,
  as in the desugaring: a property an initializer adds is an own property but no member. Each earlier member is a
  const binding of the body.
  Then INTRINSIC_ENUM_FINALIZE finishes that same object with the member names in declaration order (the iterator's
  order, which no own-key order of an object keeps: integer-like names come first there) and the declaration's
  binding is initialized with it. A member's name is any IdentifierName or string (proposal-enum). One that
  is an identifier name (IsBinding: written as one, or a string that spells one) is declared without the check a
  binding's name gets: a reserved word (class, "class"), yield or await where they are reserved (13.1.1) or
  arguments in a class field initializer or static block (15.7.1) is bound like any other. Where such a name is no
  IdentifierReference, the reference is what is refused and the member is reached through the enum (E.class);
  where it is one, as await is in an arrow function inside a static block, it reads the member. Any other string
  ("%this", "#a", "a b", "") binds nothing: the compiler's own locals (%this, %home, %newtarget, a class's #name
  keys) have such names, and a member must not shadow them }
{ ---------------- namespaces (#1551) ---------------- }

{ the nearest non-arrow function is a namespace's body }
function TCompiler.InNamespaceBody: Boolean;
var F: TFuncState;
begin
  F := FS;
  while (F <> nil) and F.IsArrow do F := F.Parent;
  Result := (F <> nil) and F.IsNamespaceBody;
end;

{ the names one namespace declaration exports (Consts: those a const declares) }
procedure NamespaceExportsOf(D: TGocciaNamespaceDeclaration; Names, Consts: TStringList);
var I, K: Integer; N: TGocciaASTNode; Decl: TGocciaStatement; VD: TGocciaVariableDeclaration;
  Before: Integer; L: TObjectList<TGocciaASTNode>; Found: TStringList;
begin
  L := TGocciaBlockStatement(D.Body.Body).Nodes;
  Found := TStringList.Create;
  try
    for I := 0 to L.Count - 1 do
    begin
      N := L[I];
      Found.Clear;
      if N is TGocciaNamespaceExportVariables then
      begin
        Decl := TGocciaNamespaceExportVariables(N).Declaration;
        if Decl is TGocciaVariableDeclaration then
        begin
          VD := TGocciaVariableDeclaration(Decl);
          for K := 0 to High(VD.Variables) do
            if VD.Variables[K].IsPattern then PatternNames(VD.Variables[K].Pattern, Found)
            else Found.Add(VD.Variables[K].Name);
          if VD.IsConst then Consts.AddStrings(Found);
        end
        else if Decl is TGocciaDestructuringDeclaration then
        begin
          PatternNames(TGocciaDestructuringDeclaration(Decl).Pattern, Found);
          if TGocciaDestructuringDeclaration(Decl).IsConst then Consts.AddStrings(Found);
        end;
        Names.AddStrings(Found);
      end
      else if N is TGocciaNamespaceExportBinding then
      begin
        Names.Add(TGocciaNamespaceExportBinding(N).Name);
        if TGocciaNamespaceExportBinding(N).IsConst then Consts.Add(TGocciaNamespaceExportBinding(N).Name);
      end
      else if (N is TGocciaNamespaceDeclaration) and TGocciaNamespaceDeclaration(N).IsExported and
              TGocciaNamespaceDeclaration(N).IsInstantiated then
        Names.Add(TGocciaNamespaceDeclaration(N).Name);
    end;
  finally
    Found.Free;
  end;
end;

function NewNameSet: TStringList;
begin
  Result := TStringList.Create;
  Result.UseLocale := False;
  Result.Sorted := True;
  Result.Duplicates := dupIgnore;
  Result.CaseSensitive := True;
end;

function NameArrayOf(L: TStringList): TArray<string>;
var I: Integer;
begin
  SetLength(Result, L.Count);
  for I := 0 to L.Count - 1 do Result[I] := L[I];
end;

{ the instantiated namespaces named Name that L exports }
procedure CollectExportedNamespaces(L: TObjectList<TGocciaASTNode>; const Name: string;
  Into: TList<TGocciaNamespaceDeclaration>);
var I: Integer;
begin
  for I := 0 to L.Count - 1 do
    if (L[I] is TGocciaNamespaceDeclaration) and TGocciaNamespaceDeclaration(L[I]).IsExported and
       TGocciaNamespaceDeclaration(L[I]).IsInstantiated and (TGocciaNamespaceDeclaration(L[I]).Name = Name) then
      Into.Add(TGocciaNamespaceDeclaration(L[I]));
end;

{ asked of every statement of a list, several times over (MarkNamespaceBindings): HoistBlock's class masks, looked up
  in a cache by class, in place of two `is` tests }
function NamespaceOf(X: TGocciaASTNode): TGocciaNamespaceDeclaration;
begin
  Result := NamespaceOfMask(X, ClassMaskOf(HoistMaskCache, HoistMaskClasses, X));
end;

{ Every declaration in Group is one namespace (one name, merged): each gets what all of them export, added to what
  an earlier, wider merge gave it, and their exported namespaces of one name are merged the same way, whichever of
  the group's bodies declares them, as TypeScript merges their symbols: two namespace A.B blocks are one A.B. }
procedure MergeNamespaceGroup(Group: TList<TGocciaNamespaceDeclaration>);
var I, J, K: Integer; Names, Consts, Done, Enums, Bound: TStringList; L: TObjectList<TGocciaASTNode>;
  Nested: TList<TGocciaNamespaceDeclaration>; D: TGocciaNamespaceDeclaration; Nm: string;
begin
  Names := NewNameSet;
  Consts := NewNameSet;
  Done := NewNameSet;
  Enums := NewNameSet;
  Bound := NewNameSet;
  Nested := TList<TGocciaNamespaceDeclaration>.Create;
  try
    { tsc merges an exported enum, or an exported namespace after it, across the blocks of one namespace; an enum is
      frozen when its declaration ends (ADR 0305), so a later block that would add to one is refused before any code
      runs, as a namespace after an enum of its name is }
    for I := 0 to Group.Count - 1 do
    begin
      L := TGocciaBlockStatement(Group[I].Body.Body).Nodes;
      Bound.Clear;
      for J := 0 to L.Count - 1 do
        if (L[J] is TGocciaNamespaceExportBinding) and not TGocciaNamespaceExportBinding(L[J]).Ambient then
          Bound.Add(TGocciaNamespaceExportBinding(L[J]).Name);
      for J := 0 to L.Count - 1 do
        if (L[J] is TGocciaEnumDeclaration) and (Bound.IndexOf(TGocciaEnumDeclaration(L[J]).Name) >= 0) then
        begin
          Nm := TGocciaEnumDeclaration(L[J]).Name;
          if Enums.IndexOf(Nm) >= 0 then RaiseEarlyError(Format(SErrorNamespaceEnumTwice, [Nm]), L[J]);
        end
        else if (L[J] is TGocciaNamespaceDeclaration) and TGocciaNamespaceDeclaration(L[J]).IsExported and
                TGocciaNamespaceDeclaration(L[J]).IsInstantiated and
                (Enums.IndexOf(TGocciaNamespaceDeclaration(L[J]).Name) >= 0) then
          RaiseEarlyError(Format(SErrorNamespaceMergesEnum, [TGocciaNamespaceDeclaration(L[J]).Name]), L[J]);
      for J := 0 to L.Count - 1 do
        if (L[J] is TGocciaEnumDeclaration) and (Bound.IndexOf(TGocciaEnumDeclaration(L[J]).Name) >= 0) then
          Enums.Add(TGocciaEnumDeclaration(L[J]).Name);
    end;
    for I := 0 to Group.Count - 1 do
    begin
      NamespaceExportsOf(Group[I], Names, Consts);
      for K := 0 to High(Group[I].ExportNames) do Names.Add(Group[I].ExportNames[K]);
      for K := 0 to High(Group[I].ConstExportNames) do Consts.Add(Group[I].ConstExportNames[K]);
    end;
    for I := 0 to Group.Count - 1 do
    begin
      Group[I].ExportNames := NameArrayOf(Names);
      Group[I].ConstExportNames := NameArrayOf(Consts);
    end;
    for I := 0 to Group.Count - 1 do
    begin
      L := TGocciaBlockStatement(Group[I].Body.Body).Nodes;
      for J := 0 to L.Count - 1 do
      begin
        if not (L[J] is TGocciaNamespaceDeclaration) then Continue;
        D := TGocciaNamespaceDeclaration(L[J]);
        if not D.IsExported or not D.IsInstantiated or (Done.IndexOf(D.Name) >= 0) then Continue;
        Done.Add(D.Name);
        Nested.Clear;
        for K := I to Group.Count - 1 do
          CollectExportedNamespaces(TGocciaBlockStatement(Group[K].Body.Body).Nodes, D.Name, Nested);
        MergeNamespaceGroup(Nested);
      end;
    end;
  finally
    Nested.Free;
    Bound.Free;
    Enums.Free;
    Done.Free;
    Consts.Free;
    Names.Free;
  end;
end;

{ A statement list's namespaces: which of them declares its name's binding (the first instantiated one of a name
  after no function, class or enum of it, as the parser's ValidateStatementListDeclarations merges them), and what
  each exports, merged over every namespace of its name (MergeNamespaceGroup). }
procedure MarkNamespaceBindings(L: TList<TGocciaASTNode>);
var I, J: Integer; N: TGocciaASTNode; D: TGocciaNamespaceDeclaration; Mergeable, Done: TStringList;
  Nss, Group: TList<TGocciaNamespaceDeclaration>;
begin
  Nss := nil;
  for I := 0 to L.Count - 1 do
    if NamespaceOf(L[I]) <> nil then
    begin
      Nss := TList<TGocciaNamespaceDeclaration>.Create;
      Break;
    end;
  if Nss = nil then Exit;
  Mergeable := NewNameSet;
  Done := NewNameSet;
  Group := TList<TGocciaNamespaceDeclaration>.Create;
  try
    for I := 0 to L.Count - 1 do
    begin
      N := L[I];
      D := NamespaceOf(N);
      if D <> nil then
      begin
        if not D.IsInstantiated then Continue;
        D.DeclaresBinding := Mergeable.IndexOf(D.Name) < 0;
        Mergeable.Add(D.Name);
        Nss.Add(D);
      end
      else if N is TGocciaFunctionDeclaration then Mergeable.Add(TGocciaFunctionDeclaration(N).Name)
      else if N is TGocciaExportFunctionDeclaration then
        Mergeable.Add(TGocciaExportFunctionDeclaration(N).Declaration.Name)
      else if N is TGocciaClassDeclaration then Mergeable.Add(TGocciaClassDeclaration(N).ClassDefinition.Name)
      else if N is TGocciaExportClassDeclaration then
        Mergeable.Add(TGocciaExportClassDeclaration(N).Declaration.ClassDefinition.Name)
      else if (N is TGocciaExportDefaultDeclaration) and TGocciaExportDefaultDeclaration(N).IsDirectDeclaration and
              (TGocciaExportDefaultDeclaration(N).LocalName <> GOCCIA_DEFAULT_EXPORT_BINDING) then
        Mergeable.Add(TGocciaExportDefaultDeclaration(N).LocalName)
      else if N is TGocciaEnumDeclaration then Mergeable.Add(TGocciaEnumDeclaration(N).Name)
      else if N is TGocciaExportEnumDeclaration then Mergeable.Add(TGocciaExportEnumDeclaration(N).Declaration.Name);
    end;
    for I := 0 to Nss.Count - 1 do
    begin
      if Done.IndexOf(Nss[I].Name) >= 0 then Continue;
      Done.Add(Nss[I].Name);
      Group.Clear;
      for J := I to Nss.Count - 1 do
        if Nss[J].Name = Nss[I].Name then Group.Add(Nss[J]);
      MergeNamespaceGroup(Group);
    end;
  finally
    Group.Free;
    Done.Free;
    Mergeable.Free;
    Nss.Free;
  end;
end;

{ TypeScript's emit for a namespace, run as written: N is a new object (merging, N or else a new object it is set
  to; exported, the enclosing namespace's property N or else a new one, and the body's own binding N too), and the
  body runs as a function called at once, with the object in a hidden local the body's functions capture.
  In the body (and the functions in it) a name the namespace exports and the body declares no binding of reads and
  writes the object's property, as tsc's rewrite to N.x does: a with entry of kind 5 resolves it statically. }
procedure TCompiler.CompileNamespace(D: TGocciaNamespaceDeclaration);
var Save, Obj, T, J, Entry, I: Integer; Nm, SavedNs: UnicodeString; Tpl: PFuncTemplate; ExportSet, Consts: TStringList;
  SavedInit: Boolean;
begin
  if not D.IsInstantiated then Exit;
  NotePosition(D, False);
  Save := FS.FreeReg;
  PushScope(False);
  Nm := '%ns' + IntToStr(WithSerial);
  Inc(WithSerial);
  Obj := DeclareLocalInternal(Nm, True);
  if D.IsExported then
  begin
    { exported from the namespace whose body this is: that object's property, made when missing }
    T := AllocReg;
    LoadIdentInternal(CurNs, T);
    Emit(Ins(opGetProp, Obj, T, NewIC(D.Name)));
    J := EmitJ(opJT, Obj, 0);
    Emit(Ins(opNewObj, Obj, 0, 0));
    Emit(Ins(opSetProp, T, Obj, NewIC(D.Name)));
    PatchHere(J);
    FreeTo(T);
    StoreIdentStatic(D.Name, Obj, D.DeclaresBinding);
    if D.DeclaresBinding then MarkInitialized(D.Name);
  end
  else if D.DeclaresBinding then
  begin
    Emit(Ins(opNewObj, Obj, 0, 0));
    StoreIdentStatic(D.Name, Obj, True);
    MarkInitialized(D.Name);
  end
  else
  begin
    { merging with the function, class, enum or namespace of its name before it }
    LoadIdent(D.Name, Obj, D);
    J := EmitJ(opJT, Obj, 0);
    Emit(Ins(opNewObj, Obj, 0, 0));
    StoreIdent(D.Name, Obj, False, D);
    PatchHere(J);
  end;
  ExportSet := NewNameSet;
  Consts := NewNameSet;
  SavedNs := CurNs;
  SavedInit := NsInitializing;
  try
    for I := 0 to High(D.ExportNames) do ExportSet.Add(D.ExportNames[I]);
    for I := 0 to High(D.ConstExportNames) do Consts.Add(D.ConstExportNames[I]);
    PushWithEntry(Nm, nil, 0, 5, 0);
    Entry := WithCount - 1;
    WithExports[Entry] := ExportSet;
    WithConsts[Entry] := Consts;
    PendingNsEntry := Entry + 1;
    CurNs := Nm;
    NsInitializing := False;
    try
      PendingNoArguments := True;
      PendingStrict := Ord(D.Body.ParsedInStrictMode);
      NextSloppyEval := deuSloppyDirectEval in D.Body.DirectEvalUsage;
      Tpl := CompileFunction('', D.Body.Parameters, D.Body.Body, False, False, False, False, False, False);
    finally
      WithExports[Entry] := nil;
      WithConsts[Entry] := nil;
      Dec(WithCount);
      PendingNsEntry := 0;
      CurNs := SavedNs;
      NsInitializing := SavedInit;
    end;
  finally
    Consts.Free;
    ExportSet.Free;
  end;
  T := AllocRegs(2);
  EmitClosure(T, Tpl);
  Emit(Ins(opLoadUndef, T + 1, 0, 0));
  Emit(Ins(opCall, T, 0, 0));
  FreeTo(T);
  PopScope;
  FreeTo(Save);
end;

{ an exported variable declaration in a namespace's body (export const x = 1;, a destructuring one too): each
  initializer's value goes to the namespace's object, as tsc's N.x = 1 does; a declarator with no initializer writes
  nothing }
procedure TCompiler.CompileNamespaceExportVariables(D: TGocciaNamespaceExportVariables);
var R, K: Integer; SavedInit: Boolean; VD: TGocciaVariableDeclaration; DD: TGocciaDestructuringDeclaration;
begin
  SavedInit := NsInitializing;
  NsInitializing := False;
  try
    R := FS.FreeReg;
    AllocReg;
    if D.Declaration is TGocciaVariableDeclaration then
    begin
      VD := TGocciaVariableDeclaration(D.Declaration);
      for K := 0 to High(VD.Variables) do
      begin
        if not VD.Variables[K].HasInitializer then Continue;
        ExprTo(VD.Variables[K].Initializer, R);
        { BindPattern's stores are initializations, its defaults and computed keys are not }
        NsInitializing := VD.Variables[K].IsPattern;
        if VD.Variables[K].IsPattern then BindPattern(VD.Variables[K].Pattern, R, False, False)
        else StoreIdent(VD.Variables[K].Name, R, True, D);
        NsInitializing := False;
      end;
    end
    else if D.Declaration is TGocciaDestructuringDeclaration then
    begin
      DD := TGocciaDestructuringDeclaration(D.Declaration);
      if Assigned(DD.Initializer) then
      begin
        ExprTo(DD.Initializer, R);
        NsInitializing := True;
        BindPattern(DD.Pattern, R, False, False);
        NsInitializing := False;
      end;
    end;
    FreeTo(R);
  finally
    NsInitializing := SavedInit;
  end;
end;

procedure TCompiler.CompileEnum(D: TGocciaEnumDeclaration);
var Save, Obj, Reg, PrevReg, Names, I, T, S, J, K: Integer;
  { the previous member's value is a Number the compiler knows (a numeric literal, or an auto-initialized member
    counted from one), and which }
  PrevKnown: Boolean; PrevValue: Double;
  Lit: TGocciaLiteralExpression;
  { whether each member's value is one the compiler cannot see is a Number or a String }
  Unknown: array of Boolean;
  Allowed: array[0..2] of Integer;
const
  AllowedTypes: array[0..3] of UnicodeString = ('number', 'string', 'symbol', 'bigint');
begin
  SetLength(Unknown, Length(D.Members));
  Save := FS.FreeReg;
  Obj := AllocReg;
  Emit(Ins(opNewObj, Obj, 0, Min(Length(D.Members), 60)));
  Reg := AllocReg;
  Emit(Ins(opLoadNull, Reg, 0, 0));
  Emit(Ins(opSetProtoLit, Obj, Reg, 0));
  FreeTo(Obj + 1);
  PushScope(False);
  Reg := DeclareLocal(D.Name, True, D);
  Emit(Ins(opMov, Reg, Obj, 0));
  MarkInitialized(D.Name);
  PrevReg := -1;
  PrevKnown := False;
  PrevValue := 0;
  for I := 0 to High(D.Members) do
  begin
    if D.Members[I].IsBinding then Reg := DeclareLocalInternal(D.Members[I].Name, True)
    else Reg := AllocReg;
    Unknown[I] := False;
    if Assigned(D.Members[I].Initializer) then
    begin
      ExprTo(D.Members[I].Initializer, Reg);
      PrevKnown := False;
      Unknown[I] := True;
      if D.Members[I].Initializer is TGocciaLiteralExpression then
      begin
        Lit := TGocciaLiteralExpression(D.Members[I].Initializer);
        Unknown[I] := not (Lit.Kind in [lkNumber, lkString]);
        if Lit.Kind = lkNumber then
        begin
          PrevKnown := True;
          PrevValue := Lit.NumberValue;
        end;
      end;
    end
    else if I = 0 then
    begin
      { an auto-initialized first member is 0 }
      LoadNumber(0, Reg);
      PrevKnown := True;
      PrevValue := 0;
    end
    else if PrevKnown then
    begin
      { the previous value plus one, counted here: the previous member's value is a Number the compiler knows }
      PrevValue := PrevValue + 1;
      LoadNumber(PrevValue, Reg);
    end
    else
    begin
      { the previous value plus one, once it is seen to be a Number when the declaration runs: any other value
        (a String, Symbol or BigInt, or a value no member may have) leaves nothing to count from, a TypeError
        (the parser refuses one it can see is a literal of another type) }
      NoteOffset(D.Span, D.Members[I].NameOffset);   { the TypeError is at the member's name }
      T := AllocReg;
      S := AllocReg;
      Emit(Ins(opTypeof, T, PrevReg, 0));
      LoadString('number', S);
      J := EmitJ(opJSEq, T, S);
      Emit(Ins(opThrowConst, 0, 4, AtomConst(UnicodeString(Format(SErrorEnumMemberAutoNotNumber,
        [D.Members[I].Name, D.Members[I - 1].Name])))));
      PatchHere(J);
      FreeTo(T);
      Emit(Ins(opAddI, Reg, PrevReg, 1));
    end;
    if D.Members[I].IsBinding then MarkInitialized(D.Members[I].Name);
    Emit(Ins(opDefEnumMember, Obj, Reg, NewIC(D.Members[I].Name)));
    PrevReg := Reg;
  end;
  { Each member must be a Number, String, Symbol or BigInt (TC39 proposal-enum, as GocciaScript has it), looked at
    once every initializer has run, in declaration order: a member whose value the compiler cannot see is a Number
    or a String is read from the enum, as enumFinalize (builtins5.js) reads it, and its TypeError is at its
    initializer (#2932). A member is neither writable nor configurable, so in compiled code its own register holds
    the same value, but in a file whose definitions were pointed elsewhere only the enum's property is what the enum
    holds. enumFinalize checks the values again, which only bytecode compiled before this check can fail. }
  for I := 0 to High(D.Members) do
    if Unknown[I] then
    begin
      T := AllocReg;
      S := AllocReg;
      Emit(Ins(opGetProp, T, Obj, NewIC(D.Members[I].Name)));
      Emit(Ins(opTypeof, T, T, 0));
      for K := 0 to High(Allowed) do
      begin
        LoadString(AllowedTypes[K], S);
        Allowed[K] := EmitJ(opJSEq, T, S);
      end;
      LoadString(AllowedTypes[High(AllowedTypes)], S);
      J := EmitJ(opJSEq, T, S);
      if D.Members[I].InitializerOffset > 0 then
        NoteOffset(D.Span, D.Members[I].InitializerOffset)
      else
        NoteOffset(D.Span, D.Members[I].Initializer.Span.StartOffset);
      Emit(Ins(opThrowConst, 0, 4, AtomConst(UnicodeString(Format(SErrorEnumMemberType, [D.Members[I].Name])))));
      for K := 0 to High(Allowed) do PatchHere(Allowed[K]);
      PatchHere(J);
      FreeTo(T);
    end;
  PopScope;
  Reg := AllocReg;   { Obj + 1: PopScope freed the scope's registers }
  LoadString(D.Name, Reg);
  { Obj + 2: the names in declaration order (the parser refuses a name that appears twice) }
  Names := AllocReg;
  Emit(Ins(opNewArr, Names, 0, 0));
  Reg := AllocReg;
  for I := 0 to High(D.Members) do
  begin
    LoadString(D.Members[I].Name, Reg);
    Emit(Ins(opArrPush, Names, Reg, 0));
  end;
  EmitIntrinsic(INTRINSIC_ENUM_FINALIZE, Obj, 3);
  StoreIdentStatic(D.Name, Obj, True);
  MarkInitialized(D.Name);
  FreeTo(Save);
end;

{ ---------------- strict-types ---------------- }
{ types-as-comments under strict-types (Goccia.Types.Enforcement): a binding declared with a type annotation, or
  without one but with an initializer whose type is evident (a literal, a template, an object or array literal,
  a function or a construction), keeps that type; every value stored into it is checked first (opCheckType), so
  a store that fails leaves the old value }

{ opCheckType's code for a strict type, 0 for none }
function StrictCodeOf(T: TGocciaLocalType): Integer;
begin
  case T of
    sltInteger, sltFloat: Result := TYPE_NUMBER;
    sltBoolean: Result := TYPE_BOOLEAN;
    sltString: Result := TYPE_STRING;
    sltReference: Result := TYPE_OBJECT;
  else Result := 0;
  end;
end;

{ opCheckType's code for an annotation ('' none) or, without one, the initializer's evident type; 0 for none }
function StrictTypeCode(const Annotation: string; Init: TGocciaExpression): Integer;
var T: TGocciaLocalType;
begin
  Result := 0;
  if not ProfileStrictTypes then Exit;
  if Annotation <> '' then T := TypeAnnotationToLocalType(Annotation)
  else if Init <> nil then T := InferLocalType(Init)
  else Exit;
  Result := StrictCodeOf(T);
end;

{ strict-types: the value in Reg is what a function with a checked return type returns; a failed check is located at
  Line and Col (0: where the compiler stands) }
procedure TCompiler.EmitReturnCheck(Reg, Line, Col: Integer);
var SavedLine, SavedCol: Integer;
begin
  if FS.RetType = 0 then Exit;
  SavedLine := FS.CurLine;
  SavedCol := FS.CurCol;
  if Line > 0 then
  begin
    FS.CurLine := Line;
    FS.CurCol := Col;
  end;
  Emit(Ins(opCheckType, Reg, 0, FS.RetType));
  FS.CurLine := SavedLine;
  FS.CurCol := SavedCol;
end;

{ a return without a value: undefined, checked as any returned value is }
procedure TCompiler.EmitReturnUndefined(Line, Col: Integer);
var R: Integer;
begin
  if FS.RetType <> 0 then
  begin
    R := AllocReg;
    Emit(Ins(opLoadUndef, R, 0, 0));
    EmitReturnCheck(R, Line, Col);
    FreeTo(R);
  end;
  Emit(Ins(opRetUndef, 0, 0, 0));
end;

function TCompiler.BindingType(const N: UnicodeString): Integer;
var F: TFuncState; S: TScope; J: Integer;
begin
  Result := 0;
  if FindBinding(N, F, S, J) then Result := S.Bindings[J].LType;
end;

procedure TCompiler.SetBindingType(const N: UnicodeString; Code: Integer);
var F: TFuncState; S: TScope; J: Integer;
begin
  if FindBinding(N, F, S, J) then S.Bindings[J].LType := Code;
end;

procedure TCompiler.FinishMappedArgTypes(PC: Integer);
var Scope: TScope; I, Reg, LastTyped: Integer; Codes: UnicodeString;
begin
  Scope := FS.Scopes[0];
  LastTyped := 0;
  for I := 0 to Scope.Count - 1 do
  begin
    Reg := Scope.Bindings[I].Reg;
    if (Reg < 1) or (Reg > FS.NParamRegs) or (Scope.Bindings[I].LType = 0) then Continue;
    { #0 marks an untyped parameter: SetLength would leave the new characters
      as whatever the heap block held before }
    if Codes = '' then Codes := StringOfChar(WideChar(0), FS.NParamRegs);
    Codes[Reg] := WideChar(Scope.Bindings[I].LType);
    if Reg > LastTyped then LastTyped := Reg;
  end;
  if LastTyped = 0 then Exit;
  SetLength(Codes, LastTyped);
  FS.Tpl^.Code[PC] := Ins(opMapArgTypes, FS.ArgsReg, 0, AtomConst(Codes));
end;

{ a private name's class-scope binding (its key) }
function PrivKeyName(const N: string): UnicodeString; inline;
begin
  Result := '#' + UnicodeString(N);
end;

{ ---------------- decorators ---------------- }
{ TC39 proposal-decorators, as GocciaScript has them: the decorators are evaluated where their element is (a class's
  own before its heritage) into class-scope locals; once the elements are defined they are applied, each element's
  last decorator first, through the builtins5 prelude's session (the class-scope local %dec); a field's value then
  goes through the initializers its decorators returned when it is initialized }

{ in a field initializer (this is register 0): V := the value after element D's initializers (D -1: none) }
procedure TCompiler.EmitDecoratedFieldValue(D, V: Integer);
var R: Integer;
begin
  if D < 0 then Exit;
  R := AllocRegs(4);
  LoadIdentInternal('%dec', R);
  LoadNumber(D, R + 1);
  Emit(Ins(opMov, R + 2, 0, 0));
  Emit(Ins(opMov, R + 3, V, 0));
  EmitIntrinsic(INTRINSIC_DEC_FIELD, R, 4);
  Emit(Ins(opMov, V, R, 0));
  FreeTo(R);
end;

{ after the field is defined: the initializers element D's decorators added }
procedure TCompiler.EmitDecoratedFieldExtra(D: Integer);
var R: Integer;
begin
  if D < 0 then Exit;
  R := AllocRegs(3);
  LoadIdentInternal('%dec', R);
  LoadNumber(D, R + 1);
  Emit(Ins(opMov, R + 2, 0, 0));
  EmitIntrinsic(INTRINSIC_DEC_FIELD_EXTRA, R, 3);
  FreeTo(R);
end;

{ each decorator's value into the class-scope local Prefix + its index; an element's decorators are strict code
  like the rest of the class body, the class's own are not (the decorators proposal exempts the DecoratorList at
  the top level of a class) }
procedure TCompiler.EvalDecorators(const Decs: TGocciaDecoratorList; const Prefix: UnicodeString; Strict: Boolean);
var J, R: Integer;
begin
  for J := 0 to High(Decs) do
  begin
    R := DeclareLocalInternal(Prefix + UnicodeString(IntToStr(J)), True);
    if Strict then ClassHeadExprTo(Decs[J], R) else ExprTo(Decs[J], R);
  end;
end;

{ element I's decorators, its last first: a private method or accessor half's replacement goes to its local %m<I> }
procedure TCompiler.ApplyElementDecorators(Def: TGocciaClassDefinition; I: Integer);
var E: TGocciaClassElement; J, R, M: Integer; Kind: UnicodeString;
begin
  E := Def.FElements[I];
  case E.Kind of
    cekMethod: Kind := 'method';
    cekGetter: Kind := 'getter';
    cekSetter: Kind := 'setter';
    cekField: Kind := 'field';
  else Kind := 'accessor';
  end;
  M := -1;
  if E.IsPrivate and (E.Kind in [cekMethod, cekGetter, cekSetter]) then
    if not ResolveLocal(FS, '%m' + UnicodeString(IntToStr(I)), M) then M := -1;
  for J := High(E.Decorators) downto 0 do
  begin
    R := AllocRegs(8);
    LoadIdentInternal('%dec', R);
    LoadIdentInternal('%d' + UnicodeString(IntToStr(I)) + '_' + UnicodeString(IntToStr(J)), R + 1);
    LoadNumber(I, R + 2);
    LoadString(Kind, R + 3);
    if E.IsPrivate then LoadString('#' + UnicodeString(E.Name), R + 4)
    else if E.IsComputed then LoadIdentInternal('%k' + UnicodeString(IntToStr(I)), R + 4)
    else LoadString(UnicodeString(E.Name), R + 4);
    LoadNumber(Ord(E.IsStatic) or (Ord(E.IsPrivate) shl 1), R + 5);
    if M >= 0 then Emit(Ins(opMov, R + 6, M, 0)) else Emit(Ins(opLoadUndef, R + 6, 0, 0));
    if E.IsPrivate then
    begin
      if E.Kind = cekAccessor then LoadIdentInternal(PrivKeyName(E.AccessorStorageName), R + 7)
      else LoadIdentInternal(PrivKeyName(E.Name), R + 7);
    end
    else Emit(Ins(opLoadUndef, R + 7, 0, 0));
    EmitIntrinsic(INTRINSIC_DEC_ELEMENT, R, 8);
    if M >= 0 then Emit(Ins(opMov, M, R, 0));
    FreeTo(R);
  end;
end;

{ ---------------- pattern matching ---------------- }
{ TC39 proposal-pattern-matching, as GocciaScript has it (Goccia.Compiler.PatternMatching): a pattern compiles to a
  test that falls through when the subject matches and jumps to FailL when it does not, moving each binding (which
  DeclareMatchBindings declared in the clause's scope beforehand) into place as its part of the pattern matches.
  Value, extractor, key, list and rest tests call the builtins5 prelude's helpers through opIntrinsic. }

{ R[Base] := Intrinsics[Idx](R[Base], ..., R[Base + Argc - 1]) }
procedure TCompiler.EmitIntrinsic(Idx, Base, Argc: Integer);
begin
  Emit(Ins(opIntrinsic, Base, Argc, Idx));
end;

procedure TCompiler.CollectMatchNames(P: TGocciaMatchPattern; Names: TStringList);
var I: Integer;
  procedure Add(const N: string; Node: TGocciaASTNode);
  begin
    if Names.IndexOf(N) < 0 then Names.AddObject(N, Node);
  end;
begin
  if P = nil then Exit;
  if P is TGocciaBindingMatchPattern then Add(TGocciaBindingMatchPattern(P).Name, P)
  else if P is TGocciaAsMatchPattern then
  begin
    CollectMatchNames(TGocciaAsMatchPattern(P).Pattern, Names);
    Add(TGocciaAsMatchPattern(P).Name, P);
  end
  else if P is TGocciaArrayMatchPattern then
  begin
    for I := 0 to TGocciaArrayMatchPattern(P).Elements.Count - 1 do
      CollectMatchNames(TGocciaArrayMatchPattern(P).Elements[I], Names);
    CollectMatchNames(TGocciaArrayMatchPattern(P).RestPattern, Names);
  end
  else if P is TGocciaObjectMatchPattern then
  begin
    for I := 0 to TGocciaObjectMatchPattern(P).Properties.Count - 1 do
      CollectMatchNames(TGocciaObjectMatchPattern(P).Properties[I].Pattern, Names);
    CollectMatchNames(TGocciaObjectMatchPattern(P).RestPattern, Names);
  end
  else if P is TGocciaExtractorMatchPattern then
  begin
    for I := 0 to TGocciaExtractorMatchPattern(P).Arguments.Count - 1 do
      CollectMatchNames(TGocciaExtractorMatchPattern(P).Arguments[I], Names);
    CollectMatchNames(TGocciaExtractorMatchPattern(P).RestPattern, Names);
  end
  else if P is TGocciaAndMatchPattern then
  begin
    for I := 0 to TGocciaAndMatchPattern(P).Patterns.Count - 1 do
      CollectMatchNames(TGocciaAndMatchPattern(P).Patterns[I], Names);
  end
  else if P is TGocciaOrMatchPattern then
  begin
    for I := 0 to TGocciaOrMatchPattern(P).Patterns.Count - 1 do
      CollectMatchNames(TGocciaOrMatchPattern(P).Patterns[I], Names);
  end;
  { a not pattern's bindings are never visible: it matches only when its pattern does not }
end;

{ the pattern's bindings, undefined until matched, in the innermost scope (a let or const binding as written) }
procedure TCompiler.DeclareMatchBindings(P: TGocciaMatchPattern);
var Names, Consts: TStringList; I, R: Integer;
  procedure Walk(Q: TGocciaMatchPattern);
  var J: Integer;
  begin
    if Q = nil then Exit;
    if (Q is TGocciaBindingMatchPattern) and (TGocciaBindingMatchPattern(Q).DeclarationType = dtConst) then
      Consts.Add(TGocciaBindingMatchPattern(Q).Name)
    else if Q is TGocciaAsMatchPattern then
    begin
      if TGocciaAsMatchPattern(Q).DeclarationType = dtConst then Consts.Add(TGocciaAsMatchPattern(Q).Name);
      Walk(TGocciaAsMatchPattern(Q).Pattern);
    end
    else if Q is TGocciaArrayMatchPattern then
    begin
      for J := 0 to TGocciaArrayMatchPattern(Q).Elements.Count - 1 do Walk(TGocciaArrayMatchPattern(Q).Elements[J]);
      Walk(TGocciaArrayMatchPattern(Q).RestPattern);
    end
    else if Q is TGocciaObjectMatchPattern then
    begin
      for J := 0 to TGocciaObjectMatchPattern(Q).Properties.Count - 1 do
        Walk(TGocciaObjectMatchPattern(Q).Properties[J].Pattern);
      Walk(TGocciaObjectMatchPattern(Q).RestPattern);
    end
    else if Q is TGocciaExtractorMatchPattern then
    begin
      for J := 0 to TGocciaExtractorMatchPattern(Q).Arguments.Count - 1 do
        Walk(TGocciaExtractorMatchPattern(Q).Arguments[J]);
      Walk(TGocciaExtractorMatchPattern(Q).RestPattern);
    end
    else if Q is TGocciaAndMatchPattern then
      for J := 0 to TGocciaAndMatchPattern(Q).Patterns.Count - 1 do Walk(TGocciaAndMatchPattern(Q).Patterns[J])
    else if Q is TGocciaOrMatchPattern then
      for J := 0 to TGocciaOrMatchPattern(Q).Patterns.Count - 1 do Walk(TGocciaOrMatchPattern(Q).Patterns[J]);
  end;
begin
  Names := TStringList.Create;
  Names.CaseSensitive := True;
  Consts := TStringList.Create;
  Consts.CaseSensitive := True;
  try
    CollectMatchNames(P, Names);
    Walk(P);
    for I := 0 to Names.Count - 1 do
    begin
      if FS.Scopes[FS.ScopeCount - 1].Find(UnicodeString(Names[I])) >= 0 then Continue;
      R := DeclareLocal(UnicodeString(Names[I]), Consts.IndexOf(Names[I]) >= 0, TGocciaASTNode(Names.Objects[I]));
      Emit(Ins(opLoadUndef, R, 0, 0));
    end;
  finally
    Consts.Free;
    Names.Free;
  end;
end;

procedure TCompiler.StoreMatchBinding(const N: UnicodeString; Src: Integer);
var R: Integer;
begin
  if ResolveLocal(FS, N, R) then Emit(Ins(opMov, R, Src, 0))
  else raise ECompileError.Create('pattern binding ' + string(N) + ' not declared');
end;

procedure TCompiler.MatchTest(Subj: Integer; P: TGocciaMatchPattern; var FailL: TJumpList);
var Save, R, K, V, Ex, I, J: Integer; Op: TOp; F, OkL: TJumpList; Names: TStringList; Snap, Regs: array of Integer;
  Prop: TGocciaObjectMatchProperty; HasRest: Boolean;
begin
  if NativeStackPosition < StackFloor then RaiseStackExhausted(P);
  Save := FS.FreeReg;
  if P is TGocciaWildcardMatchPattern then Exit;
  if P is TGocciaBindingMatchPattern then
    StoreMatchBinding(UnicodeString(TGocciaBindingMatchPattern(P).Name), Subj)
  else if P is TGocciaValueMatchPattern then
  begin
    R := AllocRegs(2);
    Emit(Ins(opMov, R, Subj, 0));
    ExprTo(TGocciaValueMatchPattern(P).Expression, R + 1);
    EmitIntrinsic(INTRINSIC_MATCH_VALUE, R, 2);
    AddJump(FailL, EmitJ(opJF, R, 0));
  end
  else if P is TGocciaRelationalMatchPattern then
  begin
    R := AllocReg;
    ExprTo(TGocciaRelationalMatchPattern(P).Expression, R);
    case TGocciaRelationalMatchPattern(P).Operator of
      gttLess: Op := opJNLt;
      gttLessEqual: Op := opJNLe;
      gttGreater: Op := opJNGt;
      gttGreaterEqual: Op := opJNGe;
    else Op := opJNSEq;
    end;
    AddJump(FailL, EmitJ(Op, Subj, R));
  end
  else if P is TGocciaGuardMatchPattern then
    BranchFalse(TGocciaGuardMatchPattern(P).Condition, FailL)
  else if P is TGocciaAsMatchPattern then
  begin
    MatchTest(Subj, TGocciaAsMatchPattern(P).Pattern, FailL);
    StoreMatchBinding(UnicodeString(TGocciaAsMatchPattern(P).Name), Subj);
  end
  else if P is TGocciaAndMatchPattern then
  begin
    for I := 0 to TGocciaAndMatchPattern(P).Patterns.Count - 1 do
      MatchTest(Subj, TGocciaAndMatchPattern(P).Patterns[I], FailL);
  end
  else if P is TGocciaNotMatchPattern then
  begin
    SetLength(F, 0);
    MatchTest(Subj, TGocciaNotMatchPattern(P).Pattern, F);
    AddJump(FailL, EmitJ(opJmp, 0, 0));
    PatchListHere(F);
  end
  else if P is TGocciaOrMatchPattern then
  begin
    { an alternative that fails part-way leaves the bindings as they were before it }
    Names := TStringList.Create;
    Names.CaseSensitive := True;
    try
      CollectMatchNames(P, Names);
      SetLength(Snap, 0);
      SetLength(Regs, 0);
      for I := 0 to Names.Count - 1 do
        if ResolveLocal(FS, UnicodeString(Names[I]), K) then
        begin
          SetLength(Regs, Length(Regs) + 1);
          Regs[High(Regs)] := K;
          SetLength(Snap, Length(Snap) + 1);
          Snap[High(Snap)] := AllocReg;
          Emit(Ins(opMov, Snap[High(Snap)], K, 0));
        end;
    finally
      Names.Free;
    end;
    SetLength(OkL, 0);
    with TGocciaOrMatchPattern(P) do
      for I := 0 to Patterns.Count - 1 do
        if I < Patterns.Count - 1 then
        begin
          SetLength(F, 0);
          MatchTest(Subj, Patterns[I], F);
          AddJump(OkL, EmitJ(opJmp, 0, 0));
          PatchListHere(F);
          for J := 0 to High(Regs) do Emit(Ins(opMov, Regs[J], Snap[J], 0));
        end
        else
          MatchTest(Subj, Patterns[I], FailL);
    if TGocciaOrMatchPattern(P).Patterns.Count = 0 then AddJump(FailL, EmitJ(opJmp, 0, 0));
    PatchListHere(OkL);
  end
  else if P is TGocciaObjectMatchPattern then
  begin
    HasRest := Assigned(TGocciaObjectMatchPattern(P).RestPattern);
    Ex := -1;
    if HasRest then
    begin
      Ex := AllocReg;
      Emit(Ins(opNewArr, Ex, 0, 0));
    end;
    for I := 0 to TGocciaObjectMatchPattern(P).Properties.Count - 1 do
    begin
      Prop := TGocciaObjectMatchPattern(P).Properties[I];
      K := AllocReg;
      V := AllocReg;
      if Prop.Computed then
      begin
        ExprTo(Prop.KeyExpression, K);
        Emit(Ins(opToPropKey, K, K, 0));
      end
      else LoadString(UnicodeString(Prop.Key), K);
      R := AllocRegs(2);
      Emit(Ins(opMov, R, Subj, 0));
      Emit(Ins(opMov, R + 1, K, 0));
      EmitIntrinsic(INTRINSIC_MATCH_HAS, R, 2);
      AddJump(FailL, EmitJ(opJF, R, 0));
      FreeTo(R);
      Emit(Ins(opGetElem, V, Subj, K));
      MatchTest(V, Prop.Pattern, FailL);
      if HasRest then Emit(Ins(opArrPush, Ex, K, 0));
      FreeTo(K);
    end;
    if HasRest then
    begin
      R := AllocRegs(2);
      Emit(Ins(opMov, R, Subj, 0));
      Emit(Ins(opMov, R + 1, Ex, 0));
      EmitIntrinsic(INTRINSIC_MATCH_REST, R, 2);
      MatchTest(R, TGocciaObjectMatchPattern(P).RestPattern, FailL);
    end;
  end
  else if P is TGocciaArrayMatchPattern then
  begin
    R := AllocReg;
    Emit(Ins(opMov, R, Subj, 0));
    EmitIntrinsic(INTRINSIC_MATCH_LIST, R, 1);
    AddJump(FailL, EmitJ(opJUndef, R, 0));
    with TGocciaArrayMatchPattern(P) do MatchItems(R, Elements, RestPattern, HasRestWildcard, FailL);
  end
  else if P is TGocciaExtractorMatchPattern then
  begin
    R := AllocRegs(2);
    Emit(Ins(opMov, R, Subj, 0));
    ExprTo(TGocciaExtractorMatchPattern(P).MatcherExpression, R + 1);
    EmitIntrinsic(INTRINSIC_MATCH_EXTRACT, R, 2);
    AddJump(FailL, EmitJ(opJF, R, 0));
    with TGocciaExtractorMatchPattern(P) do MatchItems(R, Arguments, RestPattern, HasRestWildcard, FailL);
  end
  else
    AddJump(FailL, EmitJ(opJmp, 0, 0));
  FreeTo(Save);
end;

{ a list pattern's items against the array Items: its length (exact, or at least the count with a rest), each
  item, then the rest }
procedure TCompiler.MatchItems(Items: Integer; Elements: TGocciaMatchPatternList; Rest: TGocciaMatchPattern;
  AnyRest: Boolean; var FailL: TJumpList);
var Save, L, N, V, R, I: Integer;
begin
  Save := FS.FreeReg;
  L := AllocReg;
  N := AllocReg;
  V := AllocReg;
  Emit(Ins(opGetLength, L, Items, NewIC('length')));
  LoadNumber(Elements.Count, N);
  if Assigned(Rest) or AnyRest then AddJump(FailL, EmitJ(opJNGe, L, N))
  else AddJump(FailL, EmitJ(opJNSEq, L, N));
  for I := 0 to Elements.Count - 1 do
  begin
    if Elements[I] = nil then Continue;
    LoadNumber(I, N);
    Emit(Ins(opGetElem, V, Items, N));
    MatchTest(V, Elements[I], FailL);
  end;
  if Assigned(Rest) then
  begin
    R := AllocRegs(2);
    Emit(Ins(opMov, R, Items, 0));
    LoadNumber(Elements.Count, R + 1);
    EmitIntrinsic(INTRINSIC_MATCH_SLICE, R, 2);
    MatchTest(R, Rest, FailL);
  end;
  FreeTo(Save);
end;

{ leaves a clause's scope: on the matched path as PopScope does, and when FailL is not empty J is the jump past
  the failure path, which starts here (closing the scope's captured bindings too); J is -1 otherwise }
procedure TCompiler.PopMatchScope(var FailL: TJumpList; out J: Integer);
var Base: Integer; Cap: Boolean;
begin
  Base := FS.Scopes[FS.ScopeCount - 1].BaseReg;
  Cap := FS.Scopes[FS.ScopeCount - 1].Captured;
  PopScope;
  J := -1;
  if Length(FailL) = 0 then Exit;
  J := EmitJ(opJmp, 0, 0);
  PatchListHere(FailL);
  SetLength(FailL, 0);
  if Cap then Emit(Ins(opClose, Base, 0, 0));
end;

{ subject is pattern: whether it matches; its bindings are scoped to the expression }
procedure TCompiler.CompileIs(E: TGocciaIsExpression; Dest: Integer);
var Save, Subj, J: Integer; FailL: TJumpList;
begin
  Save := FS.FreeReg;
  Subj := AllocReg;
  ExprTo(E.Subject, Subj);
  PushScope(False);
  DeclareMatchBindings(E.Pattern);
  SetLength(FailL, 0);
  MatchTest(Subj, E.Pattern, FailL);
  Emit(Ins(opLoadTrue, Dest, 0, 0));
  PopMatchScope(FailL, J);
  if J >= 0 then
  begin
    Emit(Ins(opLoadFalse, Dest, 0, 0));
    PatchHere(J);
  end;
  FreeTo(Save);
end;

{ a match expression (when clauses, then an optional default): the first clause whose pattern matches gives the
  value, with that clause's bindings in scope; a TypeError when none does and there is no default }
procedure TCompiler.CompileMatch(E: TGocciaMatchExpression; Dest: Integer);
var Save, Subj, I, J: Integer; FailL, Ends: TJumpList;
begin
  Save := FS.FreeReg;
  Subj := AllocReg;
  ExprTo(E.Subject, Subj);
  SetLength(Ends, 0);
  for I := 0 to E.Clauses.Count - 1 do
  begin
    PushScope(False);
    DeclareMatchBindings(E.Clauses[I].Pattern);
    SetLength(FailL, 0);
    MatchTest(Subj, E.Clauses[I].Pattern, FailL);
    ExprTo(E.Clauses[I].Expression, Dest);
    PopMatchScope(FailL, J);
    if J < 0 then J := EmitJ(opJmp, 0, 0);
    AddJump(Ends, J);
  end;
  if Assigned(E.DefaultExpression) then ExprTo(E.DefaultExpression, Dest)
  else EmitIntrinsic(INTRINSIC_MATCH_FAIL, Subj, 0);
  PatchListHere(Ends);
  FreeTo(Save);
end;

{ an if condition whose && operands include subject is pattern: its bindings are in scope for the consequent }
function TCompiler.HasMatchCondition(E: TGocciaExpression): Boolean;
begin
  if E is TGocciaIsExpression then Exit(True);
  if (E is TGocciaBinaryExpression) and (TGocciaBinaryExpression(E).Operator = gttAnd) then
    Exit(HasMatchCondition(TGocciaBinaryExpression(E).Left) or HasMatchCondition(TGocciaBinaryExpression(E).Right));
  Result := False;
end;

{ such a condition, in the scope its bindings join: falls through when it holds, jumps to FailL when not }
procedure TCompiler.MatchCondition(E: TGocciaExpression; var FailL: TJumpList);
var Subj: Integer;
begin
  if (E is TGocciaBinaryExpression) and (TGocciaBinaryExpression(E).Operator = gttAnd) then
  begin
    MatchCondition(TGocciaBinaryExpression(E).Left, FailL);
    MatchCondition(TGocciaBinaryExpression(E).Right, FailL);
  end
  else if E is TGocciaIsExpression then
  begin
    Subj := AllocReg;
    ExprTo(TGocciaIsExpression(E).Subject, Subj);
    DeclareMatchBindings(TGocciaIsExpression(E).Pattern);
    MatchTest(Subj, TGocciaIsExpression(E).Pattern, FailL);
  end
  else
    BranchFalse(E, FailL);
end;

procedure TCompiler.CompileUsingDecl(D: TGocciaUsingDeclaration);
var I, R: Integer; V: TGocciaVariableInfo;
begin
  if FS.UsingCapReg < 0 then RaiseEarlyError('using declarations are not allowed here', D);
  for I := 0 to High(D.Variables) do
  begin
    V := D.Variables[I];
    R := DeclareLocal(V.Name, True, D);
    if CompileCoverage and V.HasInitializer then CovCountInitializer(V.Initializer, nil, V.NameOffset);
    if V.HasInitializer then ExprToNamed(V.Initializer, R, V.Name)
    else Emit(Ins(opLoadUndef, R, 0, 0));
    MarkInitialized(V.Name);
    AddUsingResource(R, D.IsAwait);
  end;
end;

{ 14.7.5.7 ForIn/OfBodyEvaluation with a using ForDeclaration: each iteration's binding is a resource of that
  iteration's capability, disposed when the iteration completes (continue and break included) }
procedure TCompiler.CompileForOfUsingBody(S: TGocciaForOfStatement; V: Integer);
var Cap, ExcReg, OuterTry, SavedCap, R: Integer;
begin
  BeginLoop(S);
  MarkIterationScope(S.Body);
  BeginUsingRegion(S.IsAwaitUsing, Cap, ExcReg, OuterTry, SavedCap);
  R := DeclareLocal(S.BindingName, True, S);
  Emit(Ins(opMov, R, V, 0));
  AddUsingResource(R, S.IsAwaitUsing);
  Stmt(S.Body);
  EndUsingRegion(Cap, ExcReg, OuterTry, SavedCap, S.IsAwaitUsing);
end;

{ AddDisposableResource(the innermost capability, R[R], sync-dispose or async-dispose) }
procedure TCompiler.AddUsingResource(R: Integer; Async: Boolean);
var B: Integer;
begin
  B := AllocRegs(5);
  Emit(Ins(opGetGlobal, B, 0, NewICKey(UsingKey(0))));
  Emit(Ins(opLoadUndef, B + 1, 0, 0));
  Emit(Ins(opMov, B + 2, FS.UsingCapReg, 0));
  Emit(Ins(opMov, B + 3, R, 0));
  if Async then Emit(Ins(opLoadTrue, B + 4, 0, 0)) else Emit(Ins(opLoadFalse, B + 4, 0, 0));
  Emit(Ins(opCall, B, 3, 0));
  FreeTo(B);
end;

{ a region whose dispose capability DisposeResources empties when it completes: normally, by a jump out (the
  try entry's UsingCap) or by an exception (disposed with it, then rethrown) }
procedure TCompiler.BeginUsingRegion(Async: Boolean; out Cap, ExcReg, OuterTry, SavedCap: Integer);
begin
  Cap := AllocReg;
  ExcReg := AllocReg;
  Emit(Ins(opNewArr, Cap, 0, 0));
  if FS.TryCount >= Length(FS.Tries) then SetLength(FS.Tries, FS.TryCount * 2 + 4);
  FS.Tries[FS.TryCount].Block := nil;
  FS.Tries[FS.TryCount].IterReg := -1;
  FS.Tries[FS.TryCount].UsingCap := Cap;
  FS.Tries[FS.TryCount].UsingAsync := Async;
  FS.Tries[FS.TryCount].ScopeDepth := FS.ScopeCount;
  Inc(FS.TryCount);
  OuterTry := Emit(Ins(opTry, ExcReg, 1, 0));
  SavedCap := FS.UsingCapReg;
  FS.UsingCapReg := Cap;
end;

procedure TCompiler.EndUsingRegion(Cap, ExcReg, OuterTry, SavedCap: Integer; Async: Boolean);
var J: Integer;
begin
  FS.UsingCapReg := SavedCap;
  Dec(FS.TryCount);
  Emit(Ins(opEndTry, 0, 0, 0));
  EmitUsingDispose(Cap, Async, -1);
  J := EmitJ(opJmp, 0, 0);
  PatchHere(OuterTry);
  EmitUsingDispose(Cap, Async, ExcReg);
  Emit(Ins(opThrow, ExcReg, 0, 0));
  PatchHere(J);
end;

{ Loop: the loop statement, nil for a switch or a labelled statement }
procedure TCompiler.BeginLoop(Loop: TGocciaASTNode; IsSwitch: Boolean);
begin
  if FS.LoopCount >= Length(FS.Loops) then SetLength(FS.Loops, FS.LoopCount * 2 + 8);
  with FS.Loops[FS.LoopCount] do
  begin
    Labels := FS.PendingLabels;
    SetLength(BreakJumps, 0);
    SetLength(ContJumps, 0);
    ScopeDepth := FS.ScopeCount;
    TryDepth := FS.TryCount;
  end;
  FS.Loops[FS.LoopCount].IsLoop := Loop <> nil;
  FS.Loops[FS.LoopCount].Node := Loop;
  FS.Loops[FS.LoopCount].Closures := lcUnknown;
  FS.Loops[FS.LoopCount].IsSwitch := IsSwitch;
  FS.Loops[FS.LoopCount].IterBase := -1;
  FS.PendingLabels := nil;
  Inc(FS.LoopCount);
end;

{ the loop just begun runs its body in the innermost scope, one per iteration }
procedure TCompiler.MarkIterationScope(Body: TGocciaASTNode);
begin
  if MakesClosure(Body) then FS.Loops[FS.LoopCount - 1].IterBase := FS.Scopes[FS.ScopeCount - 1].BaseReg;
end;

procedure TCompiler.EndLoop(ContTarget, BreakTarget: Integer);
var I: Integer;
begin
  Dec(FS.LoopCount);
  with FS.Loops[FS.LoopCount] do
  begin
    for I := 0 to High(ContJumps) do PatchTo(ContJumps[I], ContTarget);
    for I := 0 to High(BreakJumps) do PatchTo(BreakJumps[I], BreakTarget);
    FreeAndNil(Labels);
  end;
end;

{ the finally block of FS.Tries[TryIndex], compiled where an abrupt exit leaves the try statement. The block stands
  outside the statement: its names resolve in the scope enclosing it, and its jumps go to the loops and try
  statements enclosing it. So the scopes, loops and try statements the exit leaves are hidden while it compiles, and
  their records, which the block's own overwrite, are put back for the rest of the try block. The registers of the
  hidden scopes stay allocated, so the value on its way out and their locals are kept }
procedure TCompiler.FinallyOnExit(TryIndex: Integer);
var Info: TFinallyInfo; Scopes: array of TScope; Loops: array of TLoopInfo; Tries: array of TFinallyInfo;
  Names: array of UnicodeString; Funcs: array of TFuncState; ScopeNos, Kinds, Depths: array of Integer;
  J, SavedScopes, SavedLoops, SavedTries, SavedWith, LeftWith: Integer;
begin
  Info := FS.Tries[TryIndex];
  { a break or continue of the block leaves the try statement for good, and its own closing sees no hidden scope }
  EmitCloseLeft(Info.ScopeDepth, Info.LoopDepth);
  SavedScopes := FS.ScopeCount;
  SavedLoops := FS.LoopCount;
  SavedTries := FS.TryCount;
  SavedWith := WithCount;
  SetLength(Scopes, SavedScopes - Info.ScopeDepth);
  for J := 0 to High(Scopes) do Scopes[J] := FS.Scopes[Info.ScopeDepth + J];
  SetLength(Loops, SavedLoops - Info.LoopDepth);
  for J := 0 to High(Loops) do Loops[J] := FS.Loops[Info.LoopDepth + J];
  SetLength(Tries, SavedTries - TryIndex);
  for J := 0 to High(Tries) do Tries[J] := FS.Tries[TryIndex + J];
  { the with statements inside the try statement are left too: their object environments are hidden with their
    scopes }
  while (WithCount > 0) and (WithFuncs[WithCount - 1] = FS) and (WithKinds[WithCount - 1] = 0) and
        (WithScopes[WithCount - 1] > Info.ScopeDepth) do Dec(WithCount);
  LeftWith := WithCount;
  Names := Copy(WithNames, LeftWith, SavedWith - LeftWith);
  Funcs := Copy(WithFuncs, LeftWith, SavedWith - LeftWith);
  ScopeNos := Copy(WithScopes, LeftWith, SavedWith - LeftWith);
  Kinds := Copy(WithKinds, LeftWith, SavedWith - LeftWith);
  Depths := Copy(WithDepths, LeftWith, SavedWith - LeftWith);
  FS.ScopeCount := Info.ScopeDepth;
  FS.LoopCount := Info.LoopDepth;
  FS.TryCount := TryIndex;
  try
    FinallyStmt(Info.Block);
  finally
    { a compile error in the block leaves its scopes and loops open }
    while FS.ScopeCount > Info.ScopeDepth do
    begin
      Dec(FS.ScopeCount);
      FreeAndNil(FS.Scopes[FS.ScopeCount]);
    end;
    while FS.LoopCount > Info.LoopDepth do
    begin
      Dec(FS.LoopCount);
      FreeAndNil(FS.Loops[FS.LoopCount].Labels);
    end;
    for J := 0 to High(Scopes) do FS.Scopes[Info.ScopeDepth + J] := Scopes[J];
    for J := 0 to High(Loops) do FS.Loops[Info.LoopDepth + J] := Loops[J];
    for J := 0 to High(Tries) do FS.Tries[TryIndex + J] := Tries[J];
    FS.ScopeCount := SavedScopes;
    FS.LoopCount := SavedLoops;
    FS.TryCount := SavedTries;
    for J := 0 to High(Names) do
    begin
      WithNames[LeftWith + J] := Names[J];
      WithFuncs[LeftWith + J] := Funcs[J];
      WithScopes[LeftWith + J] := ScopeNos[J];
      WithKinds[LeftWith + J] := Kinds[J];
      WithDepths[LeftWith + J] := Depths[J];
    end;
    WithCount := SavedWith;
  end;
end;

const
  { the ways out of a try statement that each get a copy of a finally block with no other one inside it, besides the
    normal end and a throw. The ways after them share one copy more, so a function's code grows with its source }
  FINALLY_EXIT_COPIES = 2;
  { TFinallyExit.Token: a return, and below it each strict-types return, whose check names its own place; above it the
    break and the continue of FS.Loops[I]. So the ways that leave more statements have the smaller tokens }
  EXIT_RETURN = 0;

function BreakToken(LoopIndex: Integer): Integer; inline;
begin
  Result := 1 + 2 * LoopIndex;
end;

function ContinueToken(LoopIndex: Integer): Integer; inline;
begin
  Result := 2 + 2 * LoopIndex;
end;

function TCompiler.WayOut(Token: Integer): TFinallyExit;
begin
  Result := Default(TFinallyExit);
  Result.Token := Token;
end;

{ leaves the try statements from FS.TryCount down to ToTryDepth, on the way Way with the value in ValueReg (-1: none).
  True when a finally block on that way is the shared copy: the code then goes on after that block, in LeaveTo }
function TCompiler.EmitFinallyUnwind(ToTryDepth, ValueReg: Integer; const Way: TFinallyExit): Boolean;
var I: Integer; Saved, T: Integer;
begin
  for I := FS.TryCount - 1 downto ToTryDepth do
  begin
    Emit(Ins(opEndTry, 0, 0, 0));
    { 14.7.5.7 ForIn/OfBodyEvaluation: a break, continue or return out of the loop closes its iterator }
    if FS.Tries[I].IterReg >= 0 then Emit(Ins(opIterClose, FS.Tries[I].IterReg, 0, 0))
    else if FS.Tries[I].IterReg <= -2 then
    begin
      T := AllocReg;
      EmitAsyncIterClose(-2 - FS.Tries[I].IterReg, T);
      FreeTo(T);
    end;
    if Assigned(FS.Tries[I].Block) then
      if FS.Tries[I].Copies < FINALLY_EXIT_COPIES then
      begin
        Inc(FS.Tries[I].Copies);
        FinallyOnExit(I);
      end
      else
      begin
        EnterSharedFinally(I, ValueReg);
        SetLength(FS.Tries[I].Exits, Length(FS.Tries[I].Exits) + 1);
        FS.Tries[I].Exits[High(FS.Tries[I].Exits)] := Way;
        LoadNumber(Way.Token, FS.Tries[I].ExcReg + 1);
        AddJump(FS.Tries[I].ExitJumps, EmitJ(opJmp, 0, 0));
        Exit(True);
      end;
    if FS.Tries[I].UsingCap >= 0 then
    begin
      Saved := FS.TryCount;
      FS.TryCount := I;
      EmitUsingDispose(FS.Tries[I].UsingCap, FS.Tries[I].UsingAsync, -1);
      FS.TryCount := Saved;
    end;
  end;
  Result := False;
end;

{ the shared copy of a finally block keeps the value on its way out in the statement's ExcReg, and the token of the way
  in the register above it: every register from there on is dead once the try statement is left, and their captured
  variables are closed first }
procedure TCompiler.EnterSharedFinally(TryIndex, ValueReg: Integer);
var R: Integer;
begin
  R := FS.Tries[TryIndex].ExcReg;
  Emit(Ins(opClose, R + 1, 0, 0));
  if ValueReg >= 0 then Emit(Ins(opMov, R, ValueReg, 0)) else Emit(Ins(opLoadUndef, R, 0, 0));
end;

{ goes on with a break, a continue or a return, from FS.TryCount on: the jump itself, or what follows a shared finally
  block that it went through }
procedure TCompiler.LeaveTo(const Way: TFinallyExit; ValueReg: Integer);
var Depth, L, J: Integer;
begin
  L := -1;
  Depth := 0;
  if Way.Token > EXIT_RETURN then
  begin
    L := (Way.Token - 1) div 2;
    Depth := FS.Loops[L].TryDepth;
  end;
  if EmitFinallyUnwind(Depth, ValueReg, Way) then Exit;
  if L < 0 then
  begin
    if ValueReg < 0 then EmitReturnUndefined(Way.CheckLine, Way.CheckCol)
    else
    begin
      EmitReturnCheck(ValueReg, Way.CheckLine, Way.CheckCol);
      Emit(Ins(opRet, ValueReg, 0, 0));
    end;
    Exit;
  end;
  if FS.Loops[L].IterBase >= 0 then Emit(Ins(opClose, FS.Loops[L].IterBase, 0, 0))
  else EmitCloseLeft(FS.Loops[L].ScopeDepth, L + 1);
  J := EmitJ(opJmp, 0, 0);
  if Odd(Way.Token) then AddJump(FS.Loops[L].BreakJumps, J) else AddJump(FS.Loops[L].ContJumps, J);
end;

procedure TCompiler.CompileBreakContinue(IsBreak: Boolean; const Lbl: UnicodeString; Node: TGocciaASTNode);
var I: Integer; Found: Integer;
begin
  Found := -1;
  for I := FS.LoopCount - 1 downto 0 do
  begin
    if Lbl = '' then
    begin
      if FS.Loops[I].IsLoop or (IsBreak and FS.Loops[I].IsSwitch) then begin Found := I; Break; end;
    end
    else if Assigned(FS.Loops[I].Labels) and (FS.Loops[I].Labels.IndexOf(Lbl) >= 0) then
    begin
      Found := I; Break;
    end;
  end;
  { 14.8.1 / 14.9.1: a break or continue without a target (or across a function or static block) is an early
    error }
  if Found < 0 then
  begin
    { a label that warning recovery took off a statement around a skipped one: the parser has checked the jump
      against it }
    if Checking and (Lbl <> '') then Exit;
    RaiseEarlyError('Illegal break or continue statement: no such target', Node);
  end;
  if IsBreak then LeaveTo(WayOut(BreakToken(Found)), -1) else LeaveTo(WayOut(ContinueToken(Found)), -1);
end;

{ a finally block's normal completion leaves the statement's completion value as it was (14.15.3); a break or
  continue out of it carries the finally block's own value, undefined when none of its statements gave one }
procedure TCompiler.FinallyStmt(B: TGocciaASTNode);
var Sv: Integer;
begin
  if FS.CplP1 = 0 then begin Stmt(B); Exit; end;
  Sv := AllocReg;
  Emit(Ins(opMov, Sv, FS.CplP1 - 1, 0));
  Emit(Ins(opLoadUndef, FS.CplP1 - 1, 0, 0));
  Stmt(B);
  Emit(Ins(opMov, FS.CplP1 - 1, Sv, 0));
  FreeTo(Sv);
end;

procedure TCompiler.RaiseStackExhausted(Node: TGocciaASTNode);
begin
  RaiseLimitError(SErrorNestingStackExhausted, Node);
end;

{ a statement compiled: its node, by kind (a skipped statement is the empty one that stands for it) }
procedure TCompiler.ProfStmt(S: TGocciaASTNode);
begin
  if S is TGocciaSkippedStatement then Prof.CountNode(TGocciaEmptyStatement)
  else Prof.CountNode(S.ClassType);
end;

procedure TCompiler.CountStep;
begin
  Dec(LimitCountdown);
  if LimitCountdown <= 0 then CheckCompileLimits(LimitCountdown);
end;

procedure TCompiler.Stmt(S: TGocciaASTNode);
var Here: Byte;
begin
  if S = nil then Exit;
  if PtrUInt(@Here) < StackFloor then RaiseStackExhausted(S);
  Dec(LimitCountdown);
  if LimitCountdown <= 0 then CheckCompileLimits(LimitCountdown);
  if Prof <> nil then ProfStmt(S);
  NotePosition(S, True);
  if CompileCoverage then CovStatement(S);
  if (S is TGocciaStatement) and (TGocciaStatement(S).LabelCount > 0) then
    StmtLabeled(TGocciaStatement(S))
  else
    StmtCore(S);
end;

{ out of line: reading the labels makes string temporaries, an exception
  frame for every statement if it sat in Stmt }
procedure TCompiler.StmtLabeled(St: TGocciaStatement);
var I, Kind: Integer; Lbls: TStringList;
begin
  { a label named arguments is not an IdentifierReference: only the reserved-word rules apply to labels;
    AddLabel stores labels innermost first, so walk backwards to report the first offending label in source order }
  for I := St.LabelCount - 1 downto 0 do
    if St.Labels[I] <> 'arguments' then
    begin
      Kind := CheckIdentKind(St.Labels[I]);
      if Kind <> 0 then RaiseLabelEarlyError(IdentErrorText(Kind, St.Labels[I]), St, I);
      { await is a reserved word in module code (13.1.1) }
      if (Goal = 3) and (St.Labels[I] = 'await') then
        RaiseLabelEarlyError('Unexpected reserved word ''await''', St, I);
    end;
  { 14.13.1 / B.3.1: only a plain function declaration can be labelled, and only in non-strict code }
  if (St is TGocciaFunctionDeclaration) and (FS.Tpl^.IsStrict or TGocciaFunctionDeclaration(St).FunctionExpression.IsAsync or
     TGocciaFunctionDeclaration(St).FunctionExpression.IsGenerator) then
    RaiseEarlyError('Labelled function declarations are only allowed for plain functions in non-strict code', St);
  Lbls := NewNameList;
  for I := 0 to St.LabelCount - 1 do Lbls.Add(St.Labels[I]);
  FS.PendingLabels := Lbls;
  if (St is TGocciaForStatement) or (St is TGocciaWhileStatement) or (St is TGocciaDoWhileStatement) or
     (St is TGocciaForOfStatement) or (St is TGocciaForInStatement) then
    StmtCore(St)
  else
  begin
    BeginLoop(nil);
    StmtCore(St);
    EndLoop(Here, Here);
  end;
end;

threadvar
  { thread-owned: what holds of a Pascal class, whichever engine asks }
  StmtKinds: TKindCache;
const
  StmtClasses: array[0..19] of TClass = (TGocciaExpressionStatement, TGocciaVariableDeclaration,
    TGocciaDestructuringDeclaration, TGocciaFunctionDeclaration, TGocciaBlockStatement, TGocciaIfStatement,
    TGocciaForStatement, TGocciaWhileStatement, TGocciaDoWhileStatement, TGocciaForOfStatement,
    TGocciaForInStatement, TGocciaReturnStatement, TGocciaThrowStatement, TGocciaTryStatement,
    TGocciaClassDeclaration, TGocciaSwitchStatement, TGocciaBreakStatement, TGocciaContinueStatement,
    TGocciaEmptyStatement, TGocciaASTNode);

threadvar
  { thread-owned: what holds of a Pascal class, whichever engine asks }
  ModuleDeclKinds: TKindCache;
const
  { the import and export declarations, which only a module may contain }
  ModuleDeclClasses: array[0..9] of TClass = (TGocciaImportDeclaration, TGocciaReExportDeclaration,
    TGocciaExportDeclaration, TGocciaExportVariableDeclaration, TGocciaExportDestructuringDeclaration,
    TGocciaExportFunctionDeclaration, TGocciaExportClassDeclaration, TGocciaExportEnumDeclaration,
    TGocciaExportNamespaceDeclaration, TGocciaExportDefaultDeclaration);

{ ---------------- what the program holds and never runs ---------------- }

{ a statement warning recovery skipped, in a scope of its own: that declares the vars and the functions in it, which the
  code around it does not have }
procedure TCompiler.CompileSkipped(S: TGocciaSkippedStatement);
var I: Integer; SavedGlobalTop, SavedStrict: Boolean; Vars: TStringList; List: TList<TGocciaASTNode>;
begin
  SavedGlobalTop := GlobalTop;
  SavedStrict := FS.Tpl^.IsStrict;
  Vars := NewNameList;
  List := TList<TGocciaASTNode>.Create;
  try
    GlobalTop := False;
    if S.ReadAsNonStrict then FS.Tpl^.IsStrict := False;
    PushScope;
    CollectVarNames(S.Skipped, Vars);
    for I := 0 to Vars.Count - 1 do DeclareLocal(Vars[I], False, TGocciaASTNode(Vars.Objects[I]));
    List.Add(S.Skipped);
    HoistBlock(List);
    Stmt(S.Skipped);
    PopScope;
  finally
    List.Free;
    Vars.Free;
    FS.Tpl^.IsStrict := SavedStrict;
    GlobalTop := SavedGlobalTop;
  end;
end;

{ the class members that define nothing (TGocciaErasedClassMember): their decorators, computed keys and parameters }
procedure TCompiler.CompileErasedMembers(Def: TGocciaClassDefinition; Derived: Boolean);
var I, K, Save: Integer; Header: TGocciaFunctionExpression;
begin
  Save := FS.FreeReg;
  for I := 0 to High(Def.FErasedMembers) do
  begin
    CheckCompileLimitsNow;
    for K := 0 to High(Def.FErasedMembers[I].Decorators) do
      ClassHeadExprTo(Def.FErasedMembers[I].Decorators[K], AllocReg);
    if Def.FErasedMembers[I].Key <> nil then ClassHeadExprTo(Def.FErasedMembers[I].Key, AllocReg);
    Header := Def.FErasedMembers[I].Header;
    if Header <> nil then
      CompileFunction('', Header.Parameters, Header.Body, False, True, Def.FErasedMembers[I].IsConstructor,
        Derived and Def.FErasedMembers[I].IsConstructor, Header.IsGenerator, Header.IsAsync);
    FreeTo(Save);
  end;
end;

procedure TCompiler.StmtCore(S: TGocciaASTNode);
var R, K: Integer; T: TGocciaThrowStatement;
begin
  K := KindOf(StmtKinds, StmtClasses, S);
  if FS.CplP1 <> 0 then
  begin
    { completion values (UpdateEmpty): an expression statement's value replaces the script's; if, loops, switch, try and
      with complete with UpdateEmpty(C, undefined), so their value is undefined until a statement in them sets it }
    if (K = 0) and FS.CplSkip then FS.CplSkip := False
    else if K = 0 then
    begin
      ExprTo(TGocciaExpressionStatement(S).Expression, FS.CplP1 - 1);
      Exit;
    end;
    { a with statement is none of StmtClasses' own (K = High(StmtClasses)): only then the class test }
    if (K in [5..10, 13, 15]) or ((K = High(StmtClasses)) and (S is TGocciaWithStatement)) then
      Emit(Ins(opLoadUndef, FS.CplP1 - 1, 0, 0));
  end;
  case K of
    0: ExprDiscard(TGocciaExpressionStatement(S).Expression);
    1: CompileVarDecl(TGocciaVariableDeclaration(S));
    2: begin
         R := FS.FreeReg;
         AllocReg;
         if CompileCoverage then
           CovCountInitializer(TGocciaDestructuringDeclaration(S).Initializer, TGocciaDestructuringDeclaration(S).Pattern,
             TGocciaDestructuringDeclaration(S).Pattern.Span.StartOffset);
         ExprTo(TGocciaDestructuringDeclaration(S).Initializer, R);
         BindPattern(TGocciaDestructuringDeclaration(S).Pattern, R, True, TGocciaDestructuringDeclaration(S).IsConst);
         FreeTo(R);
       end;
    3: if (AnnexBFuncs <> nil) and AnnexBFuncs.ContainsKey(S) then EmitAnnexBCopy(TGocciaFunctionDeclaration(S));
    4: if TGocciaBlockStatement(S).NodeCount > 0 then
       begin
         PushScope;
         HoistBlock(TList<TGocciaASTNode>(TGocciaBlockStatement(S).Nodes));
         StmtList(TGocciaBlockStatement(S).Nodes);
         PopScope;
       end;
    5: CompileIf(TGocciaIfStatement(S));
    6: CompileFor(TGocciaForStatement(S));
    7: CompileWhile(TGocciaWhileStatement(S));
    8: CompileDoWhile(TGocciaDoWhileStatement(S));
    9: CompileForOf(TGocciaForOfStatement(S));
    10: CompileForIn(TGocciaForInStatement(S));
    11: CompileReturn(TGocciaReturnStatement(S));
    12: begin
          T := TGocciaThrowStatement(S);
          R := FS.FreeReg;
          AllocReg;
          ExprTo(T.Value, R);
          Emit(Ins(opThrow, R, 0, 0));
          FreeTo(R);
        end;
    13: CompileTry(TGocciaTryStatement(S));
    14: begin
          ResolveLocal(FS, TGocciaClassDeclaration(S).ClassDefinition.Name, R);
          CompileClass(TGocciaClassDeclaration(S).ClassDefinition, S, R);
          MarkInitialized(TGocciaClassDeclaration(S).ClassDefinition.Name);
        end;
    15: CompileSwitch(TGocciaSwitchStatement(S));
    16: CompileBreakContinue(True, TGocciaBreakStatement(S).TargetLabel, S);
    17: CompileBreakContinue(False, TGocciaContinueStatement(S).TargetLabel, S);
    18:
      if Checking then
        if S is TGocciaSkippedStatement then CompileSkipped(TGocciaSkippedStatement(S))
        else ExprAny(TGocciaEmptyStatement(S).SignatureHeader);
  else
    if S is TGocciaEnumDeclaration then CompileEnum(TGocciaEnumDeclaration(S))
    else if S is TGocciaNamespaceDeclaration then CompileNamespace(TGocciaNamespaceDeclaration(S))
    else if S is TGocciaExportNamespaceDeclaration then
      CompileNamespace(TGocciaExportNamespaceDeclaration(S).Declaration)
    else if S is TGocciaNamespaceExportVariables then
      CompileNamespaceExportVariables(TGocciaNamespaceExportVariables(S))
    else if (S is TGocciaNamespaceExportBinding) and TGocciaNamespaceExportBinding(S).Ambient then
      { an exported declare variable: a name and no value }
    else if S is TGocciaNamespaceExportBinding then
    begin
      { an exported function, class or enum: the namespace's object gets its value where it is declared }
      R := FS.FreeReg;
      AllocRegs(2);
      LoadIdentStatic(TGocciaNamespaceExportBinding(S).Name, R, S);
      LoadIdentInternal(CurNs, R + 1);
      Emit(Ins(opSetProp, R + 1, R, NewIC(TGocciaNamespaceExportBinding(S).Name)));
      FreeTo(R);
    end
    else if S is TGocciaUsingDeclaration then CompileUsingDecl(TGocciaUsingDeclaration(S))
    else if S is TGocciaWithStatement then CompileWith(TGocciaWithStatement(S))
    else if S is TGocciaExportDefaultDeclaration then
    begin
      { 16.2.3.7: export default: the binding *default* (or the declaration's name) gets the value; a function
        declaration was made by the prologue }
      with TGocciaExportDefaultDeclaration(S) do
        if not (IsDirectDeclaration and (Expression is TGocciaFunctionExpression)) then
        begin
          ResolveLocal(FS, LocalName, R);
          if IsDirectDeclaration and (Expression is TGocciaClassExpression) then
            CompileClass(TGocciaClassExpression(Expression).ClassDefinition, Expression, R, 'default')
          else ExprToNamed(Expression, R, 'default');
          MarkInitialized(LocalName);
        end;
    end
    { Not a complete check: the parser is what refuses an import or export below the top level. This stands behind it
      for the kinds not compiled above (export default and export namespace are) and only in code that is compiled }
    else if KindOf(ModuleDeclKinds, ModuleDeclClasses, S) < Length(ModuleDeclClasses) then
      RaiseEarlyError('An import or export declaration may only appear at the top level of a module', S)
    else RaiseUnsupported('statement', S);
  end;
end;

procedure TCompiler.CompileVarDecl(D: TGocciaVariableDeclaration);
var I, R, T, Own: Integer; V: TGocciaVariableInfo; Rf: TNameRef;
begin
  for I := 0 to High(D.Variables) do
  begin
    V := D.Variables[I];
    { Istanbul counts each declarator's initializer, before it runs }
    if CompileCoverage and V.HasInitializer then
    begin
      if V.IsPattern then CovCountInitializer(V.Initializer, V.Pattern, V.Pattern.Span.StartOffset)
      else CovCountInitializer(V.Initializer, nil, V.NameOffset);
    end;
    if V.IsPattern then
    begin
      T := FS.FreeReg; AllocReg;
      ExprTo(V.Initializer, T);
      BindPattern(V.Pattern, T, not D.IsVar, D.IsConst);
      FreeTo(T);
      Continue;
    end;
    if not D.IsVar then
    begin
      R := DeclareLocal(V.Name, D.IsConst, D);
      Own := BindingType(V.Name);
      if not V.HasInitializer then Emit(Ins(opLoadUndef, R, 0, 0))
      else if Own = 0 then CompileFieldValue(V.Initializer, R, V.Name)
      else
      begin
        { Keep the binding uninitialized until its initializer passes the check. }
        T := AllocReg;
        CompileFieldValue(V.Initializer, T, V.Name);
        Emit(Ins(opCheckType, T, 0, Own));
        Emit(Ins(opMov, R, T, 0));
        FreeTo(T);
      end;
      MarkInitialized(V.Name);
      Continue;
    end;
    if V.HasInitializer and ((WithsFor(V.Name, WithIdxScratch) > 0) or
       ((Goal in [1, 2]) and not PureRead(V.Initializer) and IsGlobalRef(V.Name))) then
    begin
      { 14.3.2.1: the initializer goes to ResolveBinding(name), resolved before it runs, which a with object
        around it can hold. The initializer can delete the global property: eval code's var is deletable, and a
        Script's var keeps a deletable property the global object already had }
      T := AllocReg;
      ResolveName(V.Name, D, Rf);
      CompileFieldValue(V.Initializer, T, V.Name);
      Own := StrictTypeCode(V.TypeAnnotation, V.Initializer);
      if (Own <> 0) and (Rf.Env < 0) then Emit(Ins(opCheckType, T, 0, Own));
      StoreIdentRef(V.Name, Rf, T);
      FreeTo(T);
      Continue;
    end;
    if V.HasInitializer then NoteWrite(V.Name);
    if not ResolveLocal(FS, V.Name, R) then
    begin
      { a var of the global environment: `var x;` leaves the binding's value alone }
      if not V.HasInitializer then Continue;
      T := AllocReg;
      CompileFieldValue(V.Initializer, T, V.Name);
      { strict-types: the value is checked against the declaration's own type first; the global property's type
        (the first declaration's) is checked by the store }
      Own := StrictTypeCode(V.TypeAnnotation, V.Initializer);
      if Own <> 0 then Emit(Ins(opCheckType, T, 0, Own));
      StoreIdent(V.Name, T, True, D);
      FreeTo(T);
      Continue;
    end;
    if V.HasInitializer and ProfileStrictTypes and
       ((BindingType(V.Name) <> 0) or (StrictTypeCode(V.TypeAnnotation, V.Initializer) <> 0)) then
    begin
      { strict-types: a var store whose binding or own declaration is typed goes to a temporary, is checked
        against the declaration's own type and the binding's, and only then reaches the binding, so a rejected
        value never reaches it; the binding keeps the type it has, or takes the declaration's }
      Own := StrictTypeCode(V.TypeAnnotation, V.Initializer);
      T := FS.FreeReg; AllocReg;
      if (V.Initializer is TGocciaFunctionExpression) or (V.Initializer is TGocciaArrowFunctionExpression) then
        CompileFuncExpr(V.Initializer, T, V.Name)
      else if V.Initializer is TGocciaClassExpression then
        CompileClass(TGocciaClassExpression(V.Initializer).ClassDefinition, V.Initializer, T, V.Name)
      else
        ExprTo(V.Initializer, T);
      if Own <> 0 then Emit(Ins(opCheckType, T, 0, Own));
      if (BindingType(V.Name) <> 0) and (BindingType(V.Name) <> Own) then
        Emit(Ins(opCheckType, T, 0, BindingType(V.Name)));
      Emit(Ins(opMov, R, T, 0));
      FreeTo(T);
      if BindingType(V.Name) = 0 then SetBindingType(V.Name, Own);
      Continue;
    end;
    if V.HasInitializer then
    begin
      if (V.Initializer is TGocciaFunctionExpression) or (V.Initializer is TGocciaArrowFunctionExpression) then
        CompileFuncExpr(V.Initializer, R, V.Name)
      else if V.Initializer is TGocciaClassExpression then
      begin
        CompileClass(TGocciaClassExpression(V.Initializer).ClassDefinition, V.Initializer, R, V.Name);
      end
      else if WritesName(V.Initializer, V.Name) then
      begin
        { a var's initializer can update the var itself (var x = x++): its value goes to the binding after it ran }
        T := FS.FreeReg; AllocReg;
        ExprTo(V.Initializer, T);
        Emit(Ins(opMov, R, T, 0));
        FreeTo(T);
      end
      else
        ExprTo(V.Initializer, R);
    end;
  end;
end;

procedure TCompiler.CompileIf(S: TGocciaIfStatement);
var FalseL: TJumpList; J, Br, ThenPath, ElsePath: Integer; Locs: TGocciaCoverageLocArray;
  { B.3.3: a function declaration as a clause is a block of its own }
  procedure ClauseStmt(C: TGocciaASTNode);
  var One: TList<TGocciaASTNode>;
  begin
    if not (C is TGocciaFunctionDeclaration) then begin Stmt(C); Exit; end;
    One := TList<TGocciaASTNode>.Create;
    try
      One.Add(C);
      PushScope;
      HoistBlock(One);
      Stmt(C);
      PopScope;
    finally
      One.Free;
    end;
  end;
begin
  SetLength(FalseL, 0);
  CheckStatementBody(S.Consequent, True, FS.Tpl^.IsStrict);
  CheckStatementBody(S.Alternate, True, FS.Tpl^.IsStrict);
  { Istanbul's if branch: two paths, the consequent (located at the whole statement) and the alternate, which it
    counts without an else too (the empty block it adds, which has no location); `istanbul ignore if` and `else`
    leave out one of them }
  Br := -1;
  ThenPath := 0;
  ElsePath := 1;
  if CompileCoverage and CovOnAt(S.Span.StartOffset) then
  begin
    if CovIgnored <> nil then
      if CovIgnored.HasHint(S, chkIf) then begin ThenPath := -1; ElsePath := 0; end
      else if CovIgnored.HasHint(S, chkElse) then ElsePath := -1;
    SetLength(Locs, 2 - Ord((ThenPath < 0) or (ElsePath < 0)));
    if ThenPath >= 0 then Locs[ThenPath] := CoverageLocOfSpan(S.Span);
    if ElsePath >= 0 then
      if Assigned(S.Alternate) then
        Locs[ElsePath] := CoverageLocOfOffsets(S.Alternate.Span, LabeledStart(S.Alternate), S.Alternate.Span.EndOffset)
      else FillChar(Locs[ElsePath], SizeOf(Locs[ElsePath]), 0);
    Br := CovBranch('if', CoverageLocOfSpan(S.Span), Locs);
  end;
  if HasMatchCondition(S.Condition) then
  begin
    { the condition's pattern bindings are in scope for the consequent only }
    PushScope(False);
    MatchCondition(S.Condition, FalseL);
    CovPath(Br, ThenPath);
    ClauseStmt(S.Consequent);
    PopMatchScope(FalseL, J);
    if J >= 0 then CovPath(Br, ElsePath);
    if Assigned(S.Alternate) then
    begin
      if J < 0 then J := EmitJ(opJmp, 0, 0);
      ClauseStmt(S.Alternate);
    end;
    if J >= 0 then PatchHere(J);
    Exit;
  end;
  BranchFalse(S.Condition, FalseL);
  CovPath(Br, ThenPath);
  ClauseStmt(S.Consequent);
  if Assigned(S.Alternate) then
  begin
    J := EmitJ(opJmp, 0, 0);
    PatchListHere(FalseL);
    CovPath(Br, ElsePath);
    ClauseStmt(S.Alternate);
    PatchHere(J);
  end
  else if (Br >= 0) and (ElsePath >= 0) then
  begin
    { the false path counts too: the consequent jumps around it }
    J := EmitJ(opJmp, 0, 0);
    PatchListHere(FalseL);
    CovPath(Br, ElsePath);
    PatchHere(J);
  end
  else
    PatchListHere(FalseL);
end;

procedure TCompiler.CompileFor(S: TGocciaForStatement);
var Top, ContTarget, BreakTarget, InitClose, UpdClose: Integer; FalseL: TJumpList; HeadDepth: Integer; HasCond: Boolean;
  HL: TList<TGocciaASTNode>; UsingFor, Async: Boolean; Cap, ExcReg, OuterTry, SavedCap: Integer;
begin
  CheckStatementBody(S.Body, False, FS.Tpl^.IsStrict);
  { 14.7.4.2 a using declaration in the head: the loop runs in a region whose capability DisposeResources
    empties when the for statement completes (the bindings are const: no per-iteration copies) }
  UsingFor := S.Init is TGocciaUsingDeclaration;
  Async := False; Cap := -1; ExcReg := -1; OuterTry := -1; SavedCap := -1;
  if UsingFor then
  begin
    Async := TGocciaUsingDeclaration(S.Init).IsAwait;
    BeginUsingRegion(Async, Cap, ExcReg, OuterTry, SavedCap);
  end;
  { the capability's registers sit below the head scope, whose update frees down to its bindings }
  PushScope;
  HeadDepth := FS.ScopeCount;
  { the head's let / const names first, as a block's are: a destructuring initializer's temporaries then sit
    above them }
  if Assigned(S.Init) and
     (((S.Init is TGocciaVariableDeclaration) and not TGocciaVariableDeclaration(S.Init).IsVar) or
      ((S.Init is TGocciaDestructuringDeclaration) and not TGocciaDestructuringDeclaration(S.Init).IsVar) or
      UsingFor) then
  begin
    HL := TList<TGocciaASTNode>.Create;
    try
      HL.Add(S.Init);
      HoistBlock(HL);
    finally
      HL.Free;
    end;
  end;
  { an init expression is not an expression statement: it has no completion value }
  if S.Init is TGocciaExpressionStatement then ExprDiscard(TGocciaExpressionStatement(S.Init).Expression)
  else if Assigned(S.Init) then Stmt(S.Init);
  { 14.7.4.2 step 3 CreatePerIterationEnvironment before the first test: closures the head made keep its
    bindings, the first iteration gets copies (an opClose once the scope turns out captured) }
  InitClose := Emit(Ins(opNop, 0, 0, 0));
  Top := Here;
  SetLength(FalseL, 0);
  HasCond := Assigned(S.Condition);
  if HasCond then BranchFalse(S.Condition, FalseL);
  BeginLoop(S);
  Stmt(S.Body);
  ContTarget := Here;
  { per-iteration bindings: close the head scope's captures before the update (CreatePerIterationEnvironment);
    a closure the update itself makes belongs to the next iteration's copy }
  if Assigned(S.Update) and MakesClosure(S.Update) then UpdClose := Emit(Ins(opNop, 0, 0, 0)) else UpdClose := -1;
  if FS.Scopes[HeadDepth - 1].Captured and (UpdClose < 0) then
    Emit(Ins(opClose, FS.Scopes[HeadDepth - 1].BaseReg, 0, 0));
  if Assigned(S.Update) then
  begin
    ExprDiscard(S.Update);
    FreeTo(FS.Scopes[FS.ScopeCount - 1].BaseReg + FS.Scopes[FS.ScopeCount - 1].Count);
  end;
  if FS.Scopes[HeadDepth - 1].Captured then
  begin
    if UpdClose >= 0 then FS.Tpl^.Code[UpdClose] := Ins(opClose, FS.Scopes[HeadDepth - 1].BaseReg, 0, 0);
    FS.Tpl^.Code[InitClose] := Ins(opClose, FS.Scopes[HeadDepth - 1].BaseReg, 0, 0);
  end;
  PatchTo(EmitJ(opJmp, 0, 0), Top);
  BreakTarget := Here;
  PatchListHere(FalseL);
  EndLoop(ContTarget, BreakTarget);
  if UsingFor then EndUsingRegion(Cap, ExcReg, OuterTry, SavedCap, Async);
  PopScope;
  if UsingFor then FreeTo(Cap);
end;

procedure TCompiler.CompileWhile(S: TGocciaWhileStatement);
var Top: Integer; FalseL: TJumpList;
begin
  CheckStatementBody(S.Body, False, FS.Tpl^.IsStrict);
  Top := Here;
  SetLength(FalseL, 0);
  BranchFalse(S.Condition, FalseL);
  BeginLoop(S);
  Stmt(S.Body);
  PatchTo(EmitJ(opJmp, 0, 0), Top);
  PatchListHere(FalseL);
  EndLoop(Top, Here);
end;

procedure TCompiler.CompileDoWhile(S: TGocciaDoWhileStatement);
var Top, Cont: Integer; TrueL: TJumpList; I: Integer;
begin
  CheckStatementBody(S.Body, False, FS.Tpl^.IsStrict);
  Top := Here;
  BeginLoop(S);
  Stmt(S.Body);
  Cont := Here;
  SetLength(TrueL, 0);
  BranchTrue(S.Condition, TrueL);
  for I := 0 to High(TrueL) do PatchTo(TrueL[I], Top);
  EndLoop(Cont, Here);
end;

{ The loop runs inside a handler: an exception from the binding or the body closes the iterator (return()
  runs, its errors ignored) and is rethrown; one from next() leaves the iterator done (opIterNext clears it),
  so nothing is closed. A break out of this loop reaches the close after the loop; a jump further out, or a
  return, closes it through the Tries entry (EmitFinallyUnwind). Exhaustion closes nothing. }
{ 14.7.5.6 ForIn/OfHeadEvaluation step 2: a lexical declaration's names are uninitialized bindings of the scope the
  expression runs in }
procedure TCompiler.ForHeadExpr(E: TGocciaExpression; Dest: Integer; IsVar: Boolean; const BName: UnicodeString;
  Pat: TGocciaDestructuringPattern; Node: TGocciaASTNode);
var L: TStringList; I: Integer;
begin
  if IsVar or ((BName = '') and (Pat = nil)) then begin ExprTo(E, Dest); Exit; end;
  PushScope;
  DeclaringLexical := True;
  try
    if BName <> '' then DeclareLocal(BName, False, Node)
    else
    begin
      L := NewNameList;
      try
        PatternNames(Pat, L);
        for I := 0 to L.Count - 1 do DeclareLocal(L[I], False, TGocciaASTNode(L.Objects[I]));
      finally
        L.Free;
      end;
    end;
  finally
    DeclaringLexical := False;
  end;
  ExprTo(E, Dest);
  PopScope;
end;

procedure TCompiler.CompileForOf(S: TGocciaForOfStatement);
var It, V, Top, Exit_, R, Exc, H, JDone, JBreak: Integer; MissL: TJumpList;
begin
  CheckStatementBody(S.Body, False, FS.Tpl^.IsStrict);
  if S is TGocciaForAwaitOfStatement then begin CompileForAwaitOf(S); Exit; end;
  PushScope;
  It := AllocReg;
  AllocReg;   { the iterator record's next method }
  V := AllocReg;
  Exc := AllocReg;
  ForHeadExpr(S.Iterable, It, S.IsVar, S.BindingName, S.BindingPattern, S);
  Emit(Ins(opGetIter, It, It, 0));
  if FS.TryCount >= Length(FS.Tries) then SetLength(FS.Tries, FS.TryCount * 2 + 4);
  FS.Tries[FS.TryCount].Block := nil;
  FS.Tries[FS.TryCount].ScopeDepth := FS.ScopeCount;
  FS.Tries[FS.TryCount].IterReg := It;
  FS.Tries[FS.TryCount].UsingCap := -1;
  Inc(FS.TryCount);
  H := Emit(Ins(opTry, Exc, 1, 0));   { kind 1: cleanup, run by a generator's return completion too }
  Top := Here;
  Exit_ := Emit(Ins(opIterNext, V, It, 0));
  PushScope;
  if (S.IsUsing or S.IsAwaitUsing) and (S.BindingName <> '') then CompileForOfUsingBody(S, V)
  else
  begin
    if S.BindingName <> '' then
    begin
      if S.IsVar then StoreIdent(S.BindingName, V, False, S)
      else
      begin
        R := DeclareLocal(S.BindingName, S.IsConst, S);
        Emit(Ins(opMov, R, V, 0));
      end;
    end
    else if Assigned(S.BindingPattern) then
      BindPattern(S.BindingPattern, V, not S.IsVar, S.IsConst)
    else if Assigned(S.AssignmentTarget) then
      BindPattern(S.AssignmentTarget, V, False, False);
    { for (const x is pattern of ...): an iteration whose value does not match runs no body }
    SetLength(MissL, 0);
    if Assigned(S.MatchPattern) then
    begin
      DeclareMatchBindings(S.MatchPattern);
      MatchTest(V, S.MatchPattern, MissL);
    end;
    BeginLoop(S);
    MarkIterationScope(S.Body);
    Stmt(S.Body);
    PatchListHere(MissL);
  end;
  PopScope;
  PatchTo(EmitJ(opJmp, 0, 0), Top);
  Dec(FS.TryCount);
  { break: close, then leave }
  JBreak := Here;
  Emit(Ins(opEndTry, 0, 0, 0));
  Emit(Ins(opIterClose, It, 0, 0));
  JDone := EmitJ(opJmp, 0, 0);
  EndLoop(Top, JBreak);
  { exhausted }
  PatchHere(Exit_);
  Emit(Ins(opEndTry, 0, 0, 0));
  R := EmitJ(opJmp, 0, 0);
  { an exception in the loop }
  PatchHere(H);
  Emit(Ins(opIterCloseThrow, It, Exc, 1));
  Emit(Ins(opThrow, Exc, 0, 0));
  PatchHere(JDone);
  PatchHere(R);
  PopScope;
end;

{ 7.4.13 AsyncIteratorClose for a normal completion: return() called and awaited, its result an object }
procedure TCompiler.EmitAsyncIterClose(It, Tmp: Integer);
var J: Integer;
begin
  J := EmitJ(opAsyncIterReturn, Tmp, It);
  Emit(Ins(opAwait, Tmp, Tmp, 0));
  Emit(Ins(opIterCheckObj, Tmp, 0, 0));
  PatchHere(J);
  Emit(Ins(opLoadUndef, It, 0, 0));
end;

{ 14.7.5.6 ForIn/OfHeadEvaluation with async iteration, 14.7.5.7 ForIn/OfBodyEvaluation: each step calls
  next() and awaits the result; while that is under way the record sits in a scratch register, so an abrupt
  next() or a rejected await leaves nothing to close. A break closes the iterator (return() awaited); an
  exception from the body closes it quietly and is rethrown. }
procedure TCompiler.CompileForAwaitOf(S: TGocciaForOfStatement);
var It, Sv, V, Top, Exit_, R, Exc, Exc2, H, H2, JDone, JBreak, JQ: Integer; MissL: TJumpList;
begin
  PushScope;
  It := AllocReg;
  AllocReg;   { next }
  Sv := AllocReg;
  V := AllocReg;
  Exc := AllocReg;
  Exc2 := AllocReg;
  ForHeadExpr(S.Iterable, It, S.IsVar, S.BindingName, S.BindingPattern, S);
  Emit(Ins(opGetAsyncIter, It, It, 0));
  if FS.TryCount >= Length(FS.Tries) then SetLength(FS.Tries, FS.TryCount * 2 + 4);
  FS.Tries[FS.TryCount].Block := nil;
  FS.Tries[FS.TryCount].ScopeDepth := FS.ScopeCount;
  FS.Tries[FS.TryCount].IterReg := -2 - It;   { an async iterator: closed with EmitAsyncIterClose }
  FS.Tries[FS.TryCount].UsingCap := -1;
  Inc(FS.TryCount);
  H := Emit(Ins(opTry, Exc, 1, 0));
  Top := Here;
  Emit(Ins(opIterCallNext, V, It, 0));
  Emit(Ins(opMov, Sv, It, 0));
  Emit(Ins(opLoadUndef, It, 0, 0));
  Emit(Ins(opAwait, V, V, 0));
  Exit_ := EmitJ(opIterUnpack, V, Sv);
  Emit(Ins(opMov, It, Sv, 0));
  PushScope;
  if (S.IsUsing or S.IsAwaitUsing) and (S.BindingName <> '') then CompileForOfUsingBody(S, V)
  else
  begin
    if S.BindingName <> '' then
    begin
      if S.IsVar then StoreIdent(S.BindingName, V, False, S)
      else
      begin
        R := DeclareLocal(S.BindingName, S.IsConst, S);
        Emit(Ins(opMov, R, V, 0));
      end;
    end
    else if Assigned(S.BindingPattern) then
      BindPattern(S.BindingPattern, V, not S.IsVar, S.IsConst)
    else if Assigned(S.AssignmentTarget) then
      BindPattern(S.AssignmentTarget, V, False, False);
    { for (const x is pattern of ...): an iteration whose value does not match runs no body }
    SetLength(MissL, 0);
    if Assigned(S.MatchPattern) then
    begin
      DeclareMatchBindings(S.MatchPattern);
      MatchTest(V, S.MatchPattern, MissL);
    end;
    { the binding has the value and the pattern took what it needs: nothing reads V before the next step writes
      it, so a value the body drops is not kept by the loop while the body awaits }
    Emit(Ins(opLoadUndef, V, 0, 0));
    BeginLoop(S);
    MarkIterationScope(S.Body);
    Stmt(S.Body);
    PatchListHere(MissL);
  end;
  PopScope;
  PatchTo(EmitJ(opJmp, 0, 0), Top);
  Dec(FS.TryCount);
  JBreak := Here;
  Emit(Ins(opEndTry, 0, 0, 0));
  EmitAsyncIterClose(It, Sv);
  JDone := EmitJ(opJmp, 0, 0);
  EndLoop(Top, JBreak);
  PatchHere(Exit_);
  Emit(Ins(opEndTry, 0, 0, 0));
  R := EmitJ(opJmp, 0, 0);
  { a generator's return completion through the loop (its return() while suspended in the body): AsyncIteratorClose
    as for a normal completion (7.4.13: return()'s errors and a non-object result are thrown), then the completion
    goes on }
  PatchHere(H);
  Emit(Ins(opMov, Exc2, Exc, 0));
  Emit(Ins(opIntrinsic, Exc2, 1, INTRINSIC_IS_RETCOMP));
  JQ := EmitJ(opJF, Exc2, 0);
  EmitAsyncIterClose(It, Sv);
  Emit(Ins(opThrow, Exc, 0, 0));
  PatchHere(JQ);
  { an exception in the loop: return() called and awaited, its own failure ignored, then the rethrow }
  H2 := Emit(Ins(opTry, Exc2, 0, 0));
  JQ := EmitJ(opAsyncIterReturn, Sv, It);
  Emit(Ins(opAwait, Sv, Sv, 0));
  PatchHere(JQ);
  Emit(Ins(opEndTry, 0, 0, 0));
  PatchHere(H2);
  Emit(Ins(opThrow, Exc, 0, 0));
  PatchHere(JDone);
  PatchHere(R);
  PopScope;
end;

procedure TCompiler.CompileForIn(S: TGocciaForInStatement);
var It, V, Top, Exit_, R, ObjR, Chk: Integer;
begin
  CheckStatementBody(S.Body, False, FS.Tpl^.IsStrict);
  PushScope;
  It := AllocReg;
  AllocReg;   { opForIn's next method: the key iterator steps without a call }
  V := AllocReg;
  ObjR := AllocReg;
  Chk := AllocRegs(2);
  ForHeadExpr(S.ObjectExpression, It, S.IsVar, S.BindingName, S.BindingPattern, S);
  Emit(Ins(opForIn, It, It, ObjR));
  Top := Here;
  Exit_ := Emit(Ins(opIterNext, V, It, 0));
  { 14.7.5.9: a property deleted (or made non-enumerable) before its turn is not visited (ForInVisit) }
  Emit(Ins(opMov, Chk, V, 0));
  Emit(Ins(opMov, Chk + 1, ObjR, 0));
  Emit(Ins(opIntrinsic, Chk, 2, INTRINSIC_FORIN_VISIT));
  PatchTo(EmitJ(opJF, Chk, 0), Top);
  PushScope;
  if S.BindingName <> '' then
  begin
    if S.IsVar then StoreIdent(S.BindingName, V, False, S)
    else
    begin
      R := DeclareLocal(S.BindingName, S.IsConst, S);
      Emit(Ins(opMov, R, V, 0));
    end;
  end
  else if Assigned(S.BindingPattern) then
    BindPattern(S.BindingPattern, V, not S.IsVar, S.IsConst)
  else if Assigned(S.AssignmentTarget) then
    BindPattern(S.AssignmentTarget, V, False, False);
  BeginLoop(S);
  MarkIterationScope(S.Body);
  Stmt(S.Body);
  PopScope;
  PatchTo(EmitJ(opJmp, 0, 0), Top);
  PatchHere(Exit_);
  EndLoop(Top, Here);
  PopScope;
end;

procedure TCompiler.CompileSwitch(S: TGocciaSwitchStatement);
var D, T, I, K, DefaultIdx, Br, Path: Integer; CaseJumps: array of Integer; JDefault: Integer; Bodies: array of Integer;
  Nodes: TList<TGocciaASTNode>; Locs: TGocciaCoverageLocArray;
begin
  { Istanbul's switch branch: a path per case clause, default included }
  Br := -1;
  if CompileCoverage and CovOnAt(S.Span.StartOffset) then
  begin
    SetLength(Locs, S.Cases.Count);
    Path := 0;
    for I := 0 to S.Cases.Count - 1 do
      if CovOnAt(S.Cases[I].Span.StartOffset) then
      begin
        Locs[Path] := CoverageLocOfSpan(S.Cases[I].Span);
        Inc(Path);
      end;
    SetLength(Locs, Path);
    Br := CovBranch('switch', CoverageLocOfSpan(S.Span), Locs);
  end;
  PushScope;
  FS.Scopes[FS.ScopeCount - 1].IsSwitch := True;
  D := AllocReg;
  ExprTo(S.Discriminant, D);
  { 14.12.4: the case block's declarations are instantiated after the discriminant, before the case tests
    (which see them): lexical holes and function declarations come first }
  Nodes := TList<TGocciaASTNode>.Create;
  DefaultIdx := -1;
  for I := 0 to S.Cases.Count - 1 do
  begin
    { 14.12.1: at most one default clause; 14.12.1 (explicit resource management): no using declaration directly
      in a clause's statement list }
    if S.Cases[I].Test = nil then
    begin
      if DefaultIdx >= 0 then begin Nodes.Free; RaiseEarlyError('More than one default clause in switch statement', S.Cases[I]); end;
      DefaultIdx := I;
    end;
    for K := 0 to S.Cases[I].Consequent.Count - 1 do
    begin
      if S.Cases[I].Consequent[K] is TGocciaUsingDeclaration then
      begin
        Nodes.Free;
        RaiseEarlyError('using declarations are not allowed directly in a switch case clause', S.Cases[I].Consequent[K]);
      end;
      Nodes.Add(S.Cases[I].Consequent[K]);
    end;
  end;
  HoistBlock(Nodes);
  Nodes.Free;
  SetLength(CaseJumps, S.Cases.Count);
  DefaultIdx := -1;
  for I := 0 to S.Cases.Count - 1 do
  begin
    if S.Cases[I].Test = nil then begin DefaultIdx := I; CaseJumps[I] := -1; Continue; end;
    T := FS.FreeReg; AllocReg;
    ExprTo(S.Cases[I].Test, T);
    CaseJumps[I] := Emit(Ins(opJSEq, D, T, 0));
    FreeTo(T);
  end;
  JDefault := EmitJ(opJmp, 0, 0);
  BeginLoop(nil, True);
  SetLength(Bodies, S.Cases.Count);
  Path := 0;
  for I := 0 to S.Cases.Count - 1 do
  begin
    Bodies[I] := Here;
    if CaseJumps[I] >= 0 then PatchHere(CaseJumps[I]);
    if I = DefaultIdx then PatchHere(JDefault);
    { the clause's first statement, so a fall-through into it counts too }
    if (Br >= 0) and CovOnAt(S.Cases[I].Span.StartOffset) then
    begin
      CovPath(Br, Path);
      Inc(Path);
    end;
    StmtList(S.Cases[I].Consequent);
  end;
  if DefaultIdx < 0 then PatchHere(JDefault);
  EndLoop(Here, Here);
  PopScope;
end;

{ before a yield or an await: what is dead across it is cleared, so the suspended frame does not keep it alive.
  Every let, const or class binding of this function not initialized yet holds the hole (its register may hold
  what an exited block left there); Dest, which the resumption writes, is cleared too unless it is a variable
  already initialized (a return() at the suspension runs finally blocks that may read it). Operand is the
  suspension's own operand, read when it suspends. }
procedure TCompiler.ClearDeadAtSuspension(Dest, Operand: Integer);
var I, J: Integer; DestIsVar: Boolean;
begin
  DestIsVar := False;
  for I := 0 to FS.ScopeCount - 1 do
    for J := 0 to FS.Scopes[I].Count - 1 do
      with FS.Scopes[I].Bindings[J] do
        if (Reg < 0) or (Reg >= FS.FreeReg) then Continue
        { a switch's case block never marks its declarations initialized: they may have run }
        else if (Reg = Dest) and (not IsLexical or Initialized or FS.Scopes[I].IsSwitch) then DestIsVar := True
        else if IsLexical and not Initialized and not FS.Scopes[I].IsSwitch and (Reg <> Operand) then
        begin
          Emit(Ins(opLoadHole, Reg, 0, 0));
          if Reg = Dest then DestIsVar := True;
        end;
  if not DestIsVar and (Dest <> Operand) then Emit(Ins(opLoadUndef, Dest, 0, 0));
end;

{ after the shared copy of the finally block of Left, a try statement just compiled: to each way out of Left.Exits, the
  one whose token is in TokReg. Those that stop before the next finally block around the statement go on from here;
  several that go through that one go to its shared copy together, with their tokens, so that the code after the
  blocks of a nest grows with the number of jumps and not with that number times the depth }
procedure TCompiler.EmitFinallyExits(const Left: TFinallyInfo; TokReg: Integer);
var Ways: TFinallyExits; N, Through, Next, I: Integer;

  procedure Sort(Lo, Hi: Integer);
  var I, J, P: Integer; T: TFinallyExit;
  begin
    while Lo < Hi do
    begin
      I := Lo; J := Hi; P := Ways[(Lo + Hi) div 2].Token;
      repeat
        while Ways[I].Token < P do Inc(I);
        while Ways[J].Token > P do Dec(J);
        if I <= J then
        begin
          T := Ways[I]; Ways[I] := Ways[J]; Ways[J] := T;
          Inc(I); Dec(J);
        end;
      until I > J;
      if J - Lo < Hi - I then begin Sort(Lo, J); Lo := I; end
      else begin Sort(I, Hi); Hi := J; end;
    end;
  end;

  { the number of try statements left standing around the target of Way }
  function DepthOf(const Way: TFinallyExit): Integer;
  begin
    if Way.Token > EXIT_RETURN then Result := FS.Loops[(Way.Token - 1) div 2].TryDepth else Result := 0;
  end;

  { the ways Lo .. Hi - 1; the first Through of them count as one, which goes on through Next }
  procedure Choose(Lo, Hi: Integer);
  var Mid, R, J, K: Integer;
  begin
    if (Hi - Lo > 1) and (Hi > Through) then
    begin
      Mid := Max((Lo + Hi) div 2, Through);
      R := AllocReg;
      LoadNumber(Ways[Mid].Token, R);
      J := EmitJ(opJNLt, TokReg, R);
      FreeTo(R);
      Choose(Lo, Mid);
      PatchHere(J);
      Choose(Mid, Hi);
    end
    else if Hi - Lo > 1 then
    begin
      EmitFinallyUnwind(Next + 1, -1, Ways[Lo]);
      Emit(Ins(opEndTry, 0, 0, 0));
      EnterSharedFinally(Next, Left.ExcReg);
      Emit(Ins(opMov, FS.Tries[Next].ExcReg + 1, TokReg, 0));
      K := Length(FS.Tries[Next].Exits);
      SetLength(FS.Tries[Next].Exits, K + Hi - Lo);
      for R := Lo to Hi - 1 do FS.Tries[Next].Exits[K + R - Lo] := Ways[R];
      AddJump(FS.Tries[Next].ExitJumps, EmitJ(opJmp, 0, 0));
    end
    else if Ways[Lo].Token > EXIT_RETURN then LeaveTo(Ways[Lo], -1)
    else LeaveTo(Ways[Lo], Left.ExcReg);
  end;

begin
  Ways := Copy(Left.Exits, 0, Length(Left.Exits));
  Sort(0, High(Ways));
  { jumps that go the same way go on together }
  N := 1;
  for I := 1 to High(Ways) do
    if Ways[I].Token <> Ways[N - 1].Token then begin Ways[N] := Ways[I]; Inc(N); end;
  { the ways that leave the most come first }
  Next := FS.TryCount - 1;
  while (Next >= 0) and not Assigned(FS.Tries[Next].Block) do Dec(Next);
  Through := 0;
  while (Through < N) and (DepthOf(Ways[Through]) <= Next) do Inc(Through);
  Choose(0, N);
end;

procedure TCompiler.CompileTry(S: TGocciaTryStatement);
var Outer, Inner, ExcReg, JEnd, JEnd2, R, J, K: Integer; HasFinally, OneCopy: Boolean; MissL: TJumpList;
  PN: TStringList; CatchType: Byte; SavedLine, SavedCol: Integer; Left: TFinallyInfo;
begin
  HasFinally := Assigned(S.FinallyBlock);
  OneCopy := False;
  ExcReg := AllocReg;   { kept for the whole statement }
  if HasFinally then
  begin
    if FS.TryCount >= Length(FS.Tries) then SetLength(FS.Tries, FS.TryCount * 2 + 4);
    { copies of a block with another finally block inside would double the code with each level of a nest }
    OneCopy := HoldsFinally(S.FinallyBlock);
    FS.Tries[FS.TryCount].Block := S.FinallyBlock;
    FS.Tries[FS.TryCount].ExcReg := ExcReg;
    if OneCopy then FS.Tries[FS.TryCount].Copies := FINALLY_EXIT_COPIES else FS.Tries[FS.TryCount].Copies := 0;
    FS.Tries[FS.TryCount].Exits := nil;
    FS.Tries[FS.TryCount].ExitJumps := nil;
    FS.Tries[FS.TryCount].IterReg := -1;
    FS.Tries[FS.TryCount].UsingCap := -1;
    FS.Tries[FS.TryCount].ScopeDepth := FS.ScopeCount;
    FS.Tries[FS.TryCount].LoopDepth := FS.LoopCount;
    Inc(FS.TryCount);
    Outer := Emit(Ins(opTry, ExcReg, 1, 0));   { kind 1: finally }
  end
  else Outer := -1;
  if Assigned(S.CatchBlock) then
  begin
    if FS.TryCount >= Length(FS.Tries) then SetLength(FS.Tries, FS.TryCount * 2 + 4);
    FS.Tries[FS.TryCount].Block := nil;
    FS.Tries[FS.TryCount].IterReg := -1;
    FS.Tries[FS.TryCount].UsingCap := -1;
    FS.Tries[FS.TryCount].ScopeDepth := FS.ScopeCount;
    Inc(FS.TryCount);
    Inner := Emit(Ins(opTry, ExcReg, 0, 0));
    Stmt(S.Block);
    Dec(FS.TryCount);
    Emit(Ins(opEndTry, 0, 0, 0));
    JEnd := EmitJ(opJmp, 0, 0);
    PatchHere(Inner);
    { a throw leaves the try block's scopes without their opClose: the closures made in them keep their
      variables, whose registers the catch block may reuse. Every register above ExcReg is dead here (what the
      block's last statements left, such as a method call's receiver): they are cleared too, so a frame that
      suspends later (an await, a yield) does not keep what they held alive }
    Emit(Ins(opClose, ExcReg + 1, FS.Tpl^.MaxRegs, 0));
    { 14.15.3: the statement's value is the catch block's, UpdateEmpty(C, undefined) }
    if FS.CplP1 <> 0 then Emit(Ins(opLoadUndef, FS.CplP1 - 1, 0, 0));
    PushScope;
    FS.Scopes[FS.ScopeCount - 1].CatchBindings := MaxInt;
    if S.CatchParam <> '' then
    begin
      R := DeclareLocal(S.CatchParam, False, S.CatchParamLine, S.CatchParamColumn);
      if ProfileStrictTypes then
      begin
        { strict-types: the parameter's own annotation, or else the type of a same-named var in the block; the
          caught value is checked as it is bound, and so is every later store }
        CatchType := StrictTypeCode(S.CatchParamType, nil);
        if CatchType <> 0 then
        begin
          { a failed check is located at the parameter }
          SavedLine := FS.CurLine;
          SavedCol := FS.CurCol;
          if S.CatchParamLine > 0 then
          begin
            FS.CurLine := S.CatchParamLine;
            FS.CurCol := S.CatchParamColumn;
          end;
          Emit(Ins(opCheckType, ExcReg, 0, CatchType));
          FS.CurLine := SavedLine;
          FS.CurCol := SavedCol;
        end
        else if CatchVarTypes <> nil then CatchVarTypes.TryGetValue(S, CatchType);
        if CatchType <> 0 then SetBindingType(S.CatchParam, CatchType);
      end;
      Emit(Ins(opMov, R, ExcReg, 0));
    end
    else if Assigned(S.CatchBindingPattern) then
    begin
      { 14.15.2 CatchClauseEvaluation: the pattern's names are bindings of the catch environment from its start,
        uninitialized until the pattern binds each, so a default that reads one later in the pattern (or its
        own) is a ReferenceError }
      PN := NewNameList;
      try
        PatternNames(S.CatchBindingPattern, PN);
        DeclaringLexical := True;
        try
          for K := 0 to PN.Count - 1 do DeclareLocal(PN[K], False, TGocciaASTNode(PN.Objects[K]));
        finally
          DeclaringLexical := False;
        end;
        BindPattern(S.CatchBindingPattern, ExcReg, True, False);
        for K := 0 to PN.Count - 1 do MarkInitialized(PN[K]);
      finally
        PN.Free;
      end;
    end;
    { catch (e is pattern): an exception that does not match is thrown on (after the finally block) }
    SetLength(MissL, 0);
    if Assigned(S.CatchPattern) then
    begin
      DeclareMatchBindings(S.CatchPattern);
      MatchTest(ExcReg, S.CatchPattern, MissL);
    end;
    FS.Scopes[FS.ScopeCount - 1].CatchBindings := FS.Scopes[FS.ScopeCount - 1].Count;
    { the binding has its copy and the pattern matched (a miss jumps past the block and rethrows from ExcReg):
      nothing reads ExcReg again, so it is cleared, and an exception the block drops, or never bound, is
      reclaimable while the block runs (a finally handler writes ExcReg again when it catches) }
    Emit(Ins(opLoadUndef, ExcReg, 0, 0));
    { an empty catch block declares and runs nothing, as an empty block statement does (StmtCore) }
    if S.CatchBlock.NodeCount > 0 then
    begin
      HoistBlock(TList<TGocciaASTNode>(S.CatchBlock.Nodes));
      StmtList(S.CatchBlock.Nodes);
    end;
    if Length(MissL) > 0 then
    begin
      J := EmitJ(opJmp, 0, 0);
      PatchListHere(MissL);
      Emit(Ins(opThrow, ExcReg, 0, 0));
      PatchHere(J);
    end;
    PopScope;
    PatchHere(JEnd);
  end
  else
    Stmt(S.Block);
  if HasFinally then
  begin
    Dec(FS.TryCount);
    Left := FS.Tries[FS.TryCount];
    FS.Tries[FS.TryCount].Exits := nil;
    FS.Tries[FS.TryCount].ExitJumps := nil;
    Emit(Ins(opEndTry, 0, 0, 0));
    if OneCopy then
    begin
      { the one copy: R[ExcReg + 1] is undefined after the normal end, null after a throw, else the token of a way out }
      R := AllocReg;
      Emit(Ins(opLoadUndef, ExcReg, 0, 0));
      Emit(Ins(opLoadUndef, R, 0, 0));
      J := EmitJ(opJmp, 0, 0);
      PatchHere(Outer);
      Emit(Ins(opClose, R, 0, 0));
      Emit(Ins(opLoadNull, R, 0, 0));
      PatchHere(J);
      PatchListHere(Left.ExitJumps);
      FinallyStmt(S.FinallyBlock);
      JEnd2 := EmitJ(opJUndef, R, 0);
      if Length(Left.Exits) > 0 then
      begin
        J := EmitJ(opJNotNullish, R, 0);
        Emit(Ins(opThrow, ExcReg, 0, 0));
        PatchHere(J);
        EmitFinallyExits(Left, R);
      end
      else Emit(Ins(opThrow, ExcReg, 0, 0));
    end
    else
    begin
      FinallyStmt(S.FinallyBlock);
      JEnd2 := EmitJ(opJmp, 0, 0);
      PatchHere(Outer);
      Emit(Ins(opClose, ExcReg + 1, 0, 0));
      FinallyStmt(S.FinallyBlock);
      Emit(Ins(opThrow, ExcReg, 0, 0));
      if Length(Left.Exits) > 0 then
      begin
        R := AllocReg;
        PatchListHere(Left.ExitJumps);
        FinallyStmt(S.FinallyBlock);
        EmitFinallyExits(Left, R);
      end;
    end;
    PatchHere(JEnd2);
  end;
  FreeTo(ExcReg);
end;

{ 15.10.1 IsInTailPosition, for a return here: strict code of a function that is not a generator or async, with no
  try block, using declaration or for-of iterator that must act after the call (only a catch block without a
  finally, or a finally block, is a tail position inside a try statement: those have left TryCount), and no
  strict-types check of what the call returns }
function TCompiler.TailEligible: Boolean;
begin
  Result := FS.Tpl^.IsStrict and not FS.Tpl^.IsGenerator and not FS.Tpl^.IsAsync and (FS.TryCount = 0) and
    not FS.IsEvalOuter and not FS.IsLazyOuter and (FS.Parent <> nil) and (FS.RetType = 0);
end;

{ 15.10.2 HasCallInTailPosition: E's calls in tail position, through a conditional's branches, the right operand of
  &&, || and ??, and a comma expression's last operand (the parser keeps no parentheses) }
procedure TCompiler.CollectTailCalls(E: TGocciaExpression);
var B: TGocciaBinaryExpression; Q: TGocciaSequenceExpression;
begin
  if E is TGocciaCallExpression then
  begin
    { super(...) and import(...) are not calls of a function value }
    if TGocciaCallExpression(E).Callee is TGocciaSuperExpression then Exit;
    if TailCallCount >= Length(TailCalls) then SetLength(TailCalls, TailCallCount * 2 + 8);
    TailCalls[TailCallCount] := E;
    Inc(TailCallCount);
  end
  else if E is TGocciaTaggedTemplateExpression then
  begin
    if TailCallCount >= Length(TailCalls) then SetLength(TailCalls, TailCallCount * 2 + 8);
    TailCalls[TailCallCount] := E;
    Inc(TailCallCount);
  end
  else if E is TGocciaConditionalExpression then
  begin
    CollectTailCalls(TGocciaConditionalExpression(E).Consequent);
    CollectTailCalls(TGocciaConditionalExpression(E).Alternate);
  end
  else if E is TGocciaBinaryExpression then
  begin
    B := TGocciaBinaryExpression(E);
    if B.Operator in [gttAnd, gttOr, gttNullishCoalescing] then CollectTailCalls(B.Right);
  end
  else if E is TGocciaSequenceExpression then
  begin
    Q := TGocciaSequenceExpression(E);
    if Q.Expressions.Count > 0 then CollectTailCalls(Q.Expressions[Q.Expressions.Count - 1]);
  end;
end;

function TCompiler.IsTailCall(N: TObject): Boolean;
var I: Integer;
begin
  for I := TailCallCount - 1 downto 0 do
    if TailCalls[I] = N then Exit(True);
  Result := False;
end;

{ strict-types checks the value the function gives its caller, so after the finally blocks and iterator closes that
  can still replace it }
procedure TCompiler.CompileReturn(S: TGocciaReturnStatement);
var R, V, SavedTail: Integer; Way: TFinallyExit;
begin
  if S.HasExpression and Assigned(S.Value) and FS.Tpl^.IsAsync and FS.Tpl^.IsGenerator then
  begin
    { 14.10.1: an async generator's return awaits its operand }
    R := FS.FreeReg; AllocReg;
    ExprTo(S.Value, R);
    Emit(Ins(opAwait, R, R, 0));
    LeaveTo(WayOut(EXIT_RETURN), R);
    FreeTo(R);
    Exit;
  end;
  if S.HasExpression and Assigned(S.Value) and (FS.TryCount = 0) then
  begin
    { no finally can run between evaluating and returning: a variable's register is returned as is }
    R := FS.FreeReg;
    SavedTail := TailCallCount;
    if TailEligible then CollectTailCalls(S.Value);
    V := ExprAny(S.Value);
    EmitReturnCheck(V, S.Value.Line, S.Value.Column);
    Emit(Ins(opRet, V, 0, 0));
    TailCallCount := SavedTail;
    FreeTo(R);
    Exit;
  end;
  Way := WayOut(EXIT_RETURN);
  if FS.RetType <> 0 then
  begin
    Inc(FS.CheckedReturns);
    Way.Token := EXIT_RETURN - FS.CheckedReturns;
  end;
  if S.HasExpression and Assigned(S.Value) then
  begin
    Way.CheckLine := S.Value.Line;
    Way.CheckCol := S.Value.Column;
    R := FS.FreeReg; AllocReg;
    ExprTo(S.Value, R);
    LeaveTo(Way, R);
    FreeTo(R);
  end
  else
  begin
    Way.CheckLine := S.Line;
    Way.CheckCol := S.Column;
    LeaveTo(Way, -1);
  end;
end;

{ ---------------- classes ---------------- }

{ ---------------- classes (ES2026 15.7.14 ClassDefinitionEvaluation) ----------------
  The class scope holds the class binding, one register per private name (its key, made fresh by each
  evaluation of the class: opNewPrivName), the keys of computed fields ('%k' + element index, evaluated in
  source order with the other elements) and the closures of private methods and accessors ('%m'/'%g'/'%s' +
  index). Methods and the two generated functions below reach them as upvalues.
  - The instance initializer (template FieldInit of the constructor, run by construction for a base class and
    after super() for a derived one) adds the private methods (the brand), then the fields in source order.
  - The static initializer runs once, this = the constructor, after the static private methods: static fields
    and static blocks in source order. }

{ 8.4.3 IsAnonymousFunctionDefinition }
function IsAnonymousFunctionDefinition(E: TGocciaExpression): Boolean;
begin
  if E is TGocciaArrowFunctionExpression then Exit(True);
  if E is TGocciaFunctionExpression then Exit(TGocciaFunctionExpression(E).Name = '');
  if E is TGocciaClassExpression then Exit(TGocciaClassExpression(E).ClassDefinition.Name = '');
  Result := False;
end;

{ the name an auto-accessor's initializer gives an anonymous function or class: the accessor's own ('' for a
  computed key, whose function opSetFnName names afterwards) }
function AccessorValueName(const E: TGocciaClassElement): UnicodeString;
begin
  if E.IsComputed then Result := ''
  else if E.IsPrivate then Result := PrivKeyName(E.Name)
  else Result := UnicodeString(E.Name);
end;

{ a class definition with a decorator on it or on one of its elements (TC39 proposal-decorators) }
function ClassIsDecorated(Def: TGocciaClassDefinition): Boolean;
var I: Integer;
begin
  Result := Length(Def.FDecorators) > 0;
  if not Result then
    for I := 0 to High(Def.FElements) do
      if Length(Def.FElements[I].Decorators) > 0 then Exit(True);
end;

{ the element whose decorators a static field's (or auto-accessor's) initial value goes through, -1 for none }
function DecoratedElement(Def: TGocciaClassDefinition; ElementIndex: Integer): Integer;
begin
  if (ElementIndex >= 0) and (ElementIndex <= High(Def.FElements)) and
     (Length(Def.FElements[ElementIndex].Decorators) > 0) then Result := ElementIndex
  else Result := -1;
end;

type
  TFieldDecorations = array of Integer;

{ the same for every instance field-order entry, by its index: an entry without its element's index is the instance
  field of its name (and privacy) that comes as many times before in the elements as the name comes before in the
  field order. The elements of each name are chained in one pass and each entry takes the next of its name, so that a
  class's n fields take time in n, not n squared. }
function DecoratedFieldEntries(Def: TGocciaClassDefinition): TFieldDecorations;
var I, J: Integer; Next: array of Integer; Heads: TOrderedStringMap<Integer>; Key: UnicodeString;
begin
  SetLength(Result, Length(Def.FFieldOrder));
  for I := 0 to High(Result) do Result[I] := -1;
  { an undecorated class's elements have no decorators: every entry has none }
  if not ClassIsDecorated(Def) then Exit;
  SetLength(Next, Length(Def.FElements));
  Heads := TOrderedStringMap<Integer>.Create;
  try
    for J := High(Def.FElements) downto 0 do
      if (Def.FElements[J].Kind = cekField) and not Def.FElements[J].IsStatic and not Def.FElements[J].IsComputed then
      begin
        CheckCompileLimitsNow;   { as many as the class's source has: a look at the run's limits for each }
        if Def.FElements[J].IsPrivate then Key := '#' + Def.FElements[J].Name else Key := '.' + Def.FElements[J].Name;
        if not Heads.TryGetValue(Key, Next[J]) then Next[J] := -1;
        Heads[Key] := J;
      end;
    for I := 0 to High(Def.FFieldOrder) do
    begin
      CheckCompileLimitsNow;
      if Def.FFieldOrder[I].ElementIndex >= 0 then
        Result[I] := DecoratedElement(Def, Def.FFieldOrder[I].ElementIndex)
      else
      begin
        if Def.FFieldOrder[I].IsPrivate then Key := '#' + Def.FFieldOrder[I].Name else Key := '.' + Def.FFieldOrder[I].Name;
        if Heads.TryGetValue(Key, J) and (J >= 0) then
        begin
          Result[I] := DecoratedElement(Def, J);
          Heads[Key] := Next[J];
        end;
      end;
    end;
  finally
    Heads.Free;
  end;
end;

function ClassHasInstanceInit(Def: TGocciaClassDefinition): Boolean;
var I: Integer;
begin
  Result := Length(Def.FFieldOrder) > 0;
  if not Result then
    for I := 0 to High(Def.FElements) do
      if (Def.FElements[I].IsPrivate and not Def.FElements[I].IsStatic and
          (Def.FElements[I].Kind in [cekMethod, cekGetter, cekSetter])) or
         { a decorated instance method's added initializers run on each instance }
         (not Def.FElements[I].IsStatic and (Length(Def.FElements[I].Decorators) > 0)) then Exit(True);
end;

function ClassHasStaticInit(Def: TGocciaClassDefinition): Boolean;
var I: Integer;
begin
  for I := 0 to High(Def.FElements) do
    if Def.FElements[I].IsStatic and (Def.FElements[I].Kind in [cekField, cekStaticBlock, cekAccessor]) then Exit(True);
  for I := 0 to High(Def.FElements) do
    if (Def.FElements[I].Kind = cekStaticBlock) then Exit(True);
  Result := False;
end;

{ a field's value: a named anonymous function gets the field's name }
{ ---------------- expressions ---------------- }

function TCompiler.BinOpFor(T: TGocciaTokenType): TOp;
begin
  case T of
    gttPlus, gttPlusAssign: Result := opAdd;
    gttMinus, gttMinusAssign: Result := opSub;
    gttStar, gttStarAssign: Result := opMul;
    gttSlash, gttSlashAssign: Result := opDiv;
    gttPercent, gttPercentAssign: Result := opMod;
    gttPower, gttPowerAssign: Result := opPow;
    gttBitwiseAnd, gttBitwiseAndAssign: Result := opBitAnd;
    gttBitwiseOr, gttBitwiseOrAssign: Result := opBitOr;
    gttBitwiseXor, gttBitwiseXorAssign: Result := opBitXor;
    gttLeftShift, gttLeftShiftAssign: Result := opShl;
    gttRightShift, gttRightShiftAssign: Result := opShr;
    gttUnsignedRightShift, gttUnsignedRightShiftAssign: Result := opUShr;
    gttEqual: Result := opSEq;
    gttNotEqual: Result := opSNe;
    gttLooseEqual: Result := opEq;
    gttLooseNotEqual: Result := opNe;
    gttLess: Result := opLt;
    gttLessEqual: Result := opLe;
    gttGreater: Result := opGt;
    gttGreaterEqual: Result := opGe;
    gttInstanceof: Result := opInstanceof;
    gttIn: Result := opIn;
  else
    raise ECompileError.CreateFmt('unsupported binary operator %d', [Ord(T)]);
  end;
end;

{ evaluating E runs no code (so cannot reassign a local): a literal, or a local read straight from its register }
function TCompiler.PureRead(E: TGocciaExpression): Boolean;
var R: Integer;
begin
  if E is TGocciaLiteralExpression then Exit(True);
  Result := (E is TGocciaIdentifierExpression) and ResolveLocal(FS, TGocciaIdentifierExpression(E).Name, R) and
    not InTDZ(TGocciaIdentifierExpression(E).Name) and not ParamInTDZ(TGocciaIdentifierExpression(E).Name, R) and
    ((WithCount = 0) or (WithsFor(TGocciaIdentifierExpression(E).Name, WithIdxScratch) = 0));
end;

{ an object expression ExprAny reads from a register that nothing evaluated after it can reassign: this outside a
  derived constructor (where super() binds it) and outside arrows, or a local const binding }
function TCompiler.StableBase(E: TGocciaExpression): Boolean;
var I, J: Integer; N: UnicodeString;
begin
  if E is TGocciaThisExpression then Exit(not FS.IsArrow and not InDerivedCtor);
  if not (E is TGocciaIdentifierExpression) then Exit(False);
  N := TGocciaIdentifierExpression(E).Name;
  if InTDZ(N) or ((WithCount > 0) and (WithsFor(N, WithIdxScratch) > 0)) then Exit(False);
  for I := FS.ScopeCount - 1 downto 0 do
  begin
    J := FS.Scopes[I].Find(N);
    if J >= 0 then Exit(FS.Scopes[I].Bindings[J].IsConst);
  end;
  Result := False;
end;

{ only the function's own instructions write its locals (TPrivScan finds nothing in its body or parameters), so an
  expression can reassign one only by writing it itself }
function TCompiler.LocalsPrivate: Boolean;
var Sc: TPrivScan; I: Integer;
begin
  if FS.PrivState < 0 then
  begin
    FS.PrivState := 0;
    if FS.PrivParamsOk and not FS.IsEvalOuter and ((FS.PrivBody <> nil) or (FS.PrivNodes <> nil)) then
    begin
      Sc := TPrivScan.Create;
      try
        if FS.PrivBody <> nil then Sc.VisitChild(FS.PrivBody);
        if FS.PrivNodes <> nil then
          for I := 0 to FS.PrivNodes.Count - 1 do Sc.VisitChild(FS.PrivNodes[I]);
        if not Sc.Found then FS.PrivState := 1;
      finally
        Sc.Free;
      end;
    end;
  end;
  Result := FS.PrivState = 1;
end;

{ base E of an assignment to its property (key K, nil for a named one; value V) read from its own register: a
  local that nothing evaluated after it can reassign (StableBase, or LocalsPrivate and neither K nor V writes
  it) }
function TCompiler.OwnBase(E: TGocciaExpression; K, V: TGocciaExpression): Boolean;
var N: UnicodeString;
begin
  if StableBase(E) then Exit(True);
  if not PureRead(E) or not (E is TGocciaIdentifierExpression) or not LocalsPrivate then Exit(False);
  N := TGocciaIdentifierExpression(E).Name;
  Result := ((K = nil) or not WritesName(K, N)) and not WritesName(V, N);
end;

{ an assignment or update whose value, when unused, need not be copied (TopDiscard) }
function TCompiler.IsDiscardable(E: TGocciaExpression): Boolean;
begin
  Result := (E is TGocciaAssignmentExpression) or (E is TGocciaIncrementExpression) or
    (E is TGocciaPropertyAssignmentExpression) or (E is TGocciaComputedPropertyAssignmentExpression) or
    (E is TGocciaCompoundAssignmentExpression) or IsPreludeDefine(E);
end;

{ an assignment of any form, its value the assigned one }
function TCompiler.IsAssignment(E: TGocciaExpression): Boolean;
begin
  Result := (E is TGocciaAssignmentExpression) or (E is TGocciaIncrementExpression) or
    (E is TGocciaPropertyAssignmentExpression) or (E is TGocciaComputedPropertyAssignmentExpression) or
    (E is TGocciaCompoundAssignmentExpression) or (E is TGocciaPropertyCompoundAssignmentExpression) or
    (E is TGocciaComputedPropertyCompoundAssignmentExpression) or (E is TGocciaPrivatePropertyAssignmentExpression) or
    (E is TGocciaPrivatePropertyCompoundAssignmentExpression) or (E is TGocciaDestructuringAssignmentExpression) or
    (E is TGocciaTargetedAssignmentExpression) or (E is TGocciaCallAssignmentTargetExpression);
end;

{ a prelude's CreateDataPropertyOrThrow(O, P, V) (7.3.6): the engine's own code defines a data property in one
  instruction (opDefFieldC, ToPropertyKey(P) included), without a call and without consulting O's prototypes, as
  JavaScriptCore's builtins write @putByValDirect. The name is no binding: only a call of it compiles, in a
  prelude, where no declaration of the name shadows it (docs/adr, prelude CreateDataPropertyOrThrow) }
function TCompiler.IsPreludeDefine(E: TGocciaExpression): Boolean;
var F: TFuncState; S: TScope; J: Integer;
begin
  Result := (CompilingPrelude <> pkNone) and (E is TGocciaCallExpression) and
    (TGocciaCallExpression(E).Callee is TGocciaIdentifierExpression) and
    (TGocciaIdentifierExpression(TGocciaCallExpression(E).Callee).Name = 'CreateDataPropertyOrThrow') and
    not FindBinding('CreateDataPropertyOrThrow', F, S, J);
end;

{ O, then P, then V, each read in place where nothing evaluated after it can change it (as O[P] = V); the call's
  value is undefined }
procedure TCompiler.CompilePreludeDefine(E: TGocciaCallExpression; Dest: Integer);
var Save, O, K, V, I: Integer; OE, KE, VE: TGocciaExpression; Discard: Boolean;
begin
  Discard := TopDiscard;
  TopDiscard := False;
  if E.Arguments.Count <> 3 then raise ECompileError.Create('CreateDataPropertyOrThrow takes three arguments');
  for I := 0 to 2 do
    if E.Arguments[I] is TGocciaSpreadExpression then
      raise ECompileError.Create('CreateDataPropertyOrThrow takes three arguments');
  OE := E.Arguments[0]; KE := E.Arguments[1]; VE := E.Arguments[2];
  Save := FS.FreeReg;
  if (PureRead(KE) and PureRead(VE)) or StableBase(OE) then O := ExprAny(OE)
  else begin O := AllocReg; ExprTo(OE, O); end;
  if PureRead(VE) or StableBase(KE) then K := ExprAny(KE)
  else begin K := AllocReg; ExprTo(KE, K); end;
  V := ExprAny(VE);
  NotePosition(E, False);
  Emit(Ins(opDefFieldC, O, V, K));
  FreeTo(Save);
  if not Discard then Emit(Ins(opLoadUndef, Dest, 0, 0));
end;

function TCompiler.ExprAny(E: TGocciaExpression): Integer;
var R, K: Integer;
begin
  if E <> nil then
  begin
    K := KindOf(ExprKinds, ExprClasses, E);   { 1 identifier, 2 this, as in ExprTo }
    { a local's register, unless a with object between the reference and the binding can hold the name }
    if (K = 1) and ResolveLocal(FS, TGocciaIdentifierExpression(E).Name, R) and
       not InTDZ(TGocciaIdentifierExpression(E).Name) and not ParamInTDZ(TGocciaIdentifierExpression(E).Name, R) and
       ((WithCount = 0) or (WithsFor(TGocciaIdentifierExpression(E).Name, WithIdxScratch) = 0)) then
    begin
      if Prof <> nil then ProfExpr(E);
      Exit(R);
    end;
    if (K = 2) and not FS.IsArrow then
    begin
      { TypeScript's TS2331, as LoadThis reports it }
      if FS.IsNamespaceBody then RaiseEarlyError(SErrorNamespaceThis, E);
      if Prof <> nil then ProfExpr(E);
      if InDerivedCtor then Emit(Ins(opCheckThis, 0, 0, 0));
      Exit(0);
    end;
  end;
  R := AllocReg;
  ExprTo(E, R);
  Result := R;
end;

{ E evaluated for its effects alone (an expression statement, a for head's init or update, a comma's left
  operand). An assignment or update that is the whole of E compiles as when its value is used, or without copying it
  (TopDiscard), and its temporaries are left as they are: a collection clears a register no instruction reads again
  (Goccia.GCLive.inc, ADR 0394). Otherwise every temporary the expression wrote with a value it made, its result
  included, is set to undefined once it ends: the optimizing tier's escape analysis reads these clears as the end of
  the value (ADR 0385), so a value made here can stay in a register of its own. A temporary only a load of a binding
  declared outside E or of a constant wrote holds what that binding or the function's constants hold, and is left as
  it is; a copy of a binding E declares itself (a match clause's) is cleared, as that binding ends with E;
  what an expression leaves is dead once it ends, since a register past FreeReg is written before it is read again. A
  clear made inside a nested discarded expression leaves the register noted: it may stand on a path not taken }
procedure TCompiler.ExprDiscard(E: TGocciaExpression);
var Save, Top, OuterHigh, J: Integer; Discard: Boolean;
begin
  Save := FS.FreeReg;
  Discard := IsDiscardable(E);
  if Discard or IsAssignment(E) or (E is TGocciaLiteralExpression) then
  begin
    TopDiscard := Discard;
    ExprAny(E);
    TopDiscard := False;
    FreeTo(Save);
    Exit;
  end;
  OuterHigh := FS.TempHigh;
  FS.TempHigh := Save;
  if FS.Discards = 0 then
  begin
    for J := FS.TempFloor to Min(FS.TempDirty, Length(FS.TempWrites)) - 1 do FS.TempWrites[J] := 0;
    FS.TempFloor := Save;
    FS.TempDirty := Save;
  end;
  Inc(FS.Discards);
  try
    ExprAny(E);
    Top := Min(FS.TempHigh, Length(FS.TempWrites));
    for J := Save to Top - 1 do
      if FS.TempWrites[J] = 2 then Emit(Ins(opLoadUndef, J, 0, 0));
  finally
    Dec(FS.Discards);
    FS.TempHigh := Max(OuterHigh, FS.TempHigh);
  end;
  FreeTo(Save);
end;

{ an instruction a discarded expression compiled to: what it wrote into the register in its A operand, and into those
  past it that the VM writes too (A + 1: the object opNew constructs, the receiver opGetMethod copies, what opGetIter and
  opGetAsyncIter keep beside the iterator, an argument a call through Function.prototype.call, bound or not, moves down
  a place; B + 2: what yield* last received). A load of a constant, an upvalue or a variable, or a move of one, is 1;
  a global is 2, as its getter can make what it returns. An instruction that only reads its A register, a store or a
  check or a jump, notes nothing; one whose A names no register written only adds a clear of a register that is dead
  at the end anyway. Registers below TempFloor are not temporaries of the discarded expression }
procedure TCompiler.NoteTempWrite(I: QWord);
var A, B, R: Integer;

  procedure Note(Reg: Integer; K: Byte);
  var N, J: Integer;
  begin
    if Reg < FS.TempFloor then Exit;
    if Reg >= Length(FS.TempWrites) then
    begin
      N := Length(FS.TempWrites);
      SetLength(FS.TempWrites, Max(Reg + 1, 2 * N));
      for J := N to Length(FS.TempWrites) - 1 do FS.TempWrites[J] := 0;
    end;
    if Reg >= FS.TempDirty then FS.TempDirty := Reg + 1;
    if K > FS.TempWrites[Reg] then FS.TempWrites[Reg] := K;
  end;

  { 2 for a register that got a value the expression made, a binding the expression declares itself (a match clause's
    or an is pattern's) included, as that binding ends with it; 1 for what another binding or a constant holds }
  function Copied(Reg: Integer): Byte;
  begin
    if (Reg < Length(FS.TempWrites)) and (FS.TempWrites[Reg] = 2) then Result := 2
    else if (Reg = 0) or IsVarReg(Reg) or ((Reg < Length(FS.TempWrites)) and (FS.TempWrites[Reg] = 1)) then
      Result := 1
    else Result := 2;
  end;

begin
  A := (I shr 8) and $FFFF;
  B := (I shr 24) and $FFFF;
  case TOp(I and $FF) of
    opLoadK, opLoadI, opLoadUndef, opLoadNull, opLoadTrue, opLoadFalse, opLoadHole, opGetUpv: Note(A, 1);
    opMov: Note(A, Copied(B));
    opNop, opClose, opSetUpv, opSetGlobal, opSetGLex, opSetProp, opSetElem, opSetPriv, opCheckHole, opCheckThis,
    opIterCheckObj, opThrow, opRet, opRetUndef, opJmp, opJT, opJF, opJNullish, opJNotNullish, opJUndef, opJNotUndef,
    opJNLt, opJNLe, opJNGt, opJNGe, opJNSEq, opJSEq: ;
    opNew, opNewV, opGetIter, opGetAsyncIter:
      begin
        Note(A, 2);
        Note(A + 1, 2);
      end;
    opGetMethod:
      begin
        Note(A, 2);
        Note(A + 1, Copied(B));
      end;
    opYieldStar, opYieldStarAsync:
      begin
        Note(A, 2);
        Note(B + 2, 2);
      end;
    opCall:
      begin
        Note(A, 2);
        { a call through Function.prototype.call, or a bound one, moves each argument down a place: a register
          then holds what the one after it held }
        for R := A + 1 to A + B do
          if (R + 1 < Length(FS.TempWrites)) and (FS.TempWrites[R + 1] = 2) then Note(R, 2);
      end;
  else Note(A, 2);
  end;
end;

{ whether evaluating E may change the variable in register Reg (read in place before E): an assignment or a call
  in E (MaySideEffect), or code E runs without one (a getter, a proxy trap, a valueOf) when a closure captures the
  variable (its scope is captured) }
function TCompiler.OperandMayChange(Reg: Integer; E: TGocciaExpression): Boolean;
var I: Integer;
begin
  if MaySideEffect(E) then Exit(True);
  if (E = nil) or (E is TGocciaIdentifierExpression) or (E is TGocciaLiteralExpression) or
     (E is TGocciaThisExpression) or (E is TGocciaFunctionExpression) or (E is TGocciaArrowFunctionExpression) then
    Exit(False);
  for I := FS.ScopeCount - 1 downto 0 do
    if Reg >= FS.Scopes[I].BaseReg then Exit(FS.Scopes[I].Captured);
  Result := True;
end;

{ conservative: False only when evaluating E cannot run code or assign }
function TCompiler.MaySideEffect(E: TGocciaExpression): Boolean;
begin
  if E = nil then Exit(False);
  if (E is TGocciaIdentifierExpression) or (E is TGocciaLiteralExpression) or (E is TGocciaThisExpression) or
     (E is TGocciaFunctionExpression) or (E is TGocciaArrowFunctionExpression) then Exit(False);
  if E is TGocciaBinaryExpression then
    Exit(MaySideEffect(TGocciaBinaryExpression(E).Left) or MaySideEffect(TGocciaBinaryExpression(E).Right));
  if E is TGocciaUnaryExpression then
    Exit((TGocciaUnaryExpression(E).Operator = gttDelete) or MaySideEffect(TGocciaUnaryExpression(E).Operand));
  if E is TGocciaMemberExpression then
    Exit(MaySideEffect(TGocciaMemberExpression(E).ObjectExpr) or
      (TGocciaMemberExpression(E).Computed and MaySideEffect(TGocciaMemberExpression(E).PropertyExpression)));
  if E is TGocciaConditionalExpression then
    Exit(MaySideEffect(TGocciaConditionalExpression(E).Condition) or
      MaySideEffect(TGocciaConditionalExpression(E).Consequent) or MaySideEffect(TGocciaConditionalExpression(E).Alternate));
  Result := True;
end;

{ Dest holds a declared variable: an expression that writes Dest before it has read all its operands
  (x = y || x, or a template literal that reads x) must build its value elsewhere }
function TCompiler.IsVarReg(Dest: Integer): Boolean;
begin
  { counts per register of the bindings in the open scopes (DeclareInScope / PopScope) }
  Result := (Dest >= 0) and (Dest < Length(FS.VarRegs)) and (FS.VarRegs[Dest] > 0);
end;

procedure TCompiler.CompilePrivateGet(E: TGocciaPrivateMemberExpression; Dest: Integer; ThisDest: Integer);
var Save, O, K: Integer; IsLink: Boolean; SavedJ: TJumpList;
begin
  IsLink := ChainBegin(SavedJ);
  Save := FS.FreeReg;
  O := AllocReg;
  ChainObject(E.ObjectExpr);
  ExprTo(E.ObjectExpr, O);
  ChainLink := False;
  if E.Optional then ChainAdd(EmitJ(opJNullish, O, 0));
  K := AllocReg;
  LoadIdent(PrivKeyName(E.PrivateName), K, E);
  Emit(Ins(opGetPriv, Dest, O, K));
  ChainEnd(IsLink, SavedJ, Dest);
  FreeTo(Save);
end;

{ the nearest non-arrow function is a derived constructor: its this is unbound until super() returns }
function TCompiler.InDerivedCtor: Boolean;
var F: TFuncState;
begin
  F := FS;
  while (F.Parent <> nil) and F.IsArrow do F := F.Parent;
  { eval code: its caller's (BuildEvalDesc's %derivedthis), whether the walk stopped at the eval code or at the
    stand-in for its caller }
  if F.IsEvalOuter then Exit(F.DerivedThis);
  if (F.Parent <> nil) and F.Parent.IsEvalOuter then Exit(F.Parent.DerivedThis);
  Result := F.Tpl^.IsClassCtor and F.Tpl^.IsDerived;
end;

procedure TCompiler.LoadThis(Dest: Integer);
var R: Integer;
begin
  { TypeScript's TS2331 }
  if InNamespaceBody then RaiseEarlyError(SErrorNamespaceThis, FS.CurLine, FS.CurCol);
  { as LoadIdentStatic: a this that is not bound yet leaves a variable's register (y = this) as it was }
  R := Dest;
  if InDerivedCtor and IsVarReg(Dest) then R := AllocReg;
  if FS.IsArrow then LoadIdentInternal('%this', R)
  else if R <> 0 then Emit(Ins(opMov, R, 0, 0));
  if InDerivedCtor then Emit(Ins(opCheckThis, R, 0, 0));
  if R <> Dest then
  begin
    Emit(Ins(opMov, Dest, R, 0));
    FreeTo(R);
  end;
end;

{ a value whose anonymous function or class definition is named by the computed key in register K }
procedure TCompiler.CompileKeyedValue(Init: TGocciaExpression; V, K: Integer);
begin
  if (Init is TGocciaClassExpression) and (TGocciaClassExpression(Init).ClassDefinition.Name = '') then
  begin
    PendingClassNameP1 := K + 1;
    ExprTo(Init, V);
    Exit;
  end;
  CompileFieldValue(Init, V, '');
  if IsAnonymousFunctionDefinition(Init) then Emit(Ins(opSetFnName, V, K, 0));
end;

procedure TCompiler.CompileFieldValue(V: TGocciaExpression; Dest: Integer; const Name: UnicodeString);
begin
  if V = nil then Emit(Ins(opLoadUndef, Dest, 0, 0))
  else if (Name <> '') and ((V is TGocciaFunctionExpression) or (V is TGocciaArrowFunctionExpression)) then
    CompileFuncExpr(V, Dest, Name)
  else if (Name <> '') and (V is TGocciaClassExpression) and (TGocciaClassExpression(V).ClassDefinition.Name = '') then
    CompileClass(TGocciaClassExpression(V).ClassDefinition, V, Dest, Name)
  else
    ExprTo(V, Dest);
end;

{ the private methods and accessors of one placement (instance or static) onto the object in register Obj }
procedure TCompiler.EmitPrivateMethods(Def: TGocciaClassDefinition; Obj: Integer; Static: Boolean);
var I, J, K, R: Integer; Done: array of Boolean; E: TGocciaClassElement; Next: array of Integer;
  Last: TOrderedStringMap<Integer>;
begin
  SetLength(Done, Length(Def.FElements));
  { each private getter or setter of this placement, linked to the next one of its name, so that a pair is found
    without a scan of the elements after it for each accessor }
  SetLength(Next, Length(Def.FElements));
  Last := TOrderedStringMap<Integer>.Create;
  try
    for I := 0 to High(Def.FElements) do
    begin
      Next[I] := -1;
      E := Def.FElements[I];
      if E.IsPrivate and (E.IsStatic = Static) and (E.Kind in [cekGetter, cekSetter]) then
      begin
        CheckCompileLimitsNow;
        if Last.TryGetValue(E.Name, J) then Next[J] := I;
        Last.Add(E.Name, I);
      end;
    end;
  finally
    Last.Free;
  end;
  for I := 0 to High(Def.FElements) do
  begin
    E := Def.FElements[I];
    if Done[I] or not E.IsPrivate or (E.IsStatic <> Static) or not (E.Kind in [cekMethod, cekGetter, cekSetter]) then
      Continue;
    Done[I] := True;
    K := AllocReg;
    LoadIdentInternal(PrivKeyName(E.Name), K);
    if E.Kind = cekMethod then
    begin
      R := AllocReg;
      LoadIdentInternal('%m' + IntToStr(I), R);
      Emit(Ins(opAddPriv, Obj, R, K));
    end
    else
    begin
      { a getter and a setter of one name are one private element }
      R := AllocRegs(2);
      Emit(Ins(opLoadUndef, R, 0, 0));
      Emit(Ins(opLoadUndef, R + 1, 0, 0));
      J := I;
      while J >= 0 do
      begin
        Done[J] := True;
        if Def.FElements[J].Kind = cekGetter then LoadIdentInternal('%m' + IntToStr(J), R)
        else LoadIdentInternal('%m' + IntToStr(J), R + 1);
        J := Next[J];
      end;
      Emit(Ins(opAddPriv, Obj, R, K or ADDPRIV_ACCESSOR));
    end;
    FreeTo(K);
  end;
end;

{ the body of the instance (Static False) or static initializer; this (register 0) is the target }
{ where a class member starts for coverage: its first decorator or modifier, else -1 (the parser kept none) }
function ElementStartOf(const E: TGocciaClassElement): Integer;
begin
  if E.EndOffset > E.StartOffset then Result := E.StartOffset else Result := -1;
end;

function ElementStart(Def: TGocciaClassDefinition; M: TGocciaClassMethod; const Name: string): Integer;
var I: Integer;
begin
  Result := -1;
  for I := 0 to High(Def.FElements) do
    if Def.FElements[I].MethodNode = M then Exit(ElementStartOf(Def.FElements[I]));
end;

{ where a field of the instance initializer starts for coverage }
function FieldEntryStart(Def: TGocciaClassDefinition; const F: TGocciaFieldOrderEntry): Integer;
begin
  if (F.ElementIndex >= 0) and (F.ElementIndex <= High(Def.FElements)) then
    Exit(ElementStartOf(Def.FElements[F.ElementIndex]));
  if F.EndOffset > F.StartOffset then Result := F.StartOffset else Result := -1;
end;

procedure TCompiler.EmitClassInit(Def: TGocciaClassDefinition; Static: Boolean);
var I, V, K, C, D: Integer; F: TGocciaFieldOrderEntry; E: TGocciaClassElement; T: PFuncTemplate;
  NoParams: TGocciaParameterArray; Decorations: TFieldDecorations;
begin
  SetLength(NoParams, 0);
  if not Static then
  begin
    EmitPrivateMethods(Def, 0, False);
    if ClassIsDecorated(Def) then
    begin
      C := AllocRegs(2);
      LoadIdentInternal('%dec', C);
      Emit(Ins(opMov, C + 1, 0, 0));
      EmitIntrinsic(INTRINSIC_DEC_INSTANCE, C, 2);
      FreeTo(C);
    end;
    Decorations := DecoratedFieldEntries(Def);
    for I := 0 to High(Def.FFieldOrder) do
    begin
      F := Def.FFieldOrder[I];
      D := Decorations[I];
      V := AllocReg;
      K := AllocReg;
      if F.IsAutoAccessorStorage and (F.ElementIndex >= 0) then
      begin
        { an auto-accessor's storage: its value is named after the accessor }
        if Def.FElements[F.ElementIndex].IsComputed then
        begin
          LoadIdentInternal('%k' + UnicodeString(IntToStr(F.ElementIndex)), K);
          CompileKeyedValue(F.FieldInitializer, V, K);
        end
        else CompileFieldValue(F.FieldInitializer, V, AccessorValueName(Def.FElements[F.ElementIndex]));
        EmitDecoratedFieldValue(D, V);
        LoadIdentInternal(PrivKeyName(F.Name), K);
        Emit(Ins(opDefPrivField, 0, V, K));
      end
      else if F.IsPrivate then
      begin
        { Istanbul counts a class property's value each time the initializer runs }
        if CompileCoverage then CovCountFieldValue(F.FieldInitializer, FieldEntryStart(Def, F));
        CompileFieldValue(F.FieldInitializer, V, PrivKeyName(F.Name));
        EmitDecoratedFieldValue(D, V);
        LoadIdentInternal(PrivKeyName(F.Name), K);
        Emit(Ins(opDefPrivField, 0, V, K));
      end
      else if F.IsComputed then
      begin
        LoadIdentInternal('%k' + IntToStr(F.ElementIndex), K);
        if CompileCoverage then CovCountFieldValue(F.FieldInitializer, FieldEntryStart(Def, F));
        CompileKeyedValue(F.FieldInitializer, V, K);
        EmitDecoratedFieldValue(D, V);
        Emit(Ins(opDefFieldC, 0, V, K));
      end
      else
      begin
        if CompileCoverage then CovCountFieldValue(F.FieldInitializer, FieldEntryStart(Def, F));
        CompileFieldValue(F.FieldInitializer, V, UnicodeString(F.Name));
        EmitDecoratedFieldValue(D, V);
        Emit(Ins(opDefField, 0, V, NewIC(F.Name)));
      end;
      EmitDecoratedFieldExtra(D);
      FreeTo(V);
    end;
    Exit;
  end;
  for I := 0 to High(Def.FElements) do
  begin
    CheckCompileLimitsNow;   { a class's elements are as many as its source has: a look at the run's limits for each }
    E := Def.FElements[I];
    if not (E.IsStatic or (E.Kind = cekStaticBlock)) then Continue;
    case E.Kind of
      cekField:
        begin
          D := DecoratedElement(Def, I);
          V := AllocReg;
          K := AllocReg;
          if E.IsPrivate then
          begin
            if CompileCoverage then CovCountFieldValue(E.FieldInitializer, ElementStartOf(E));
            CompileFieldValue(E.FieldInitializer, V, PrivKeyName(E.Name));
            EmitDecoratedFieldValue(D, V);
            LoadIdentInternal(PrivKeyName(E.Name), K);
            Emit(Ins(opDefPrivField, 0, V, K));
          end
          else if E.IsComputed then
          begin
            LoadIdentInternal('%k' + IntToStr(I), K);
            if CompileCoverage then CovCountFieldValue(E.FieldInitializer, ElementStartOf(E));
            CompileKeyedValue(E.FieldInitializer, V, K);
            EmitDecoratedFieldValue(D, V);
            Emit(Ins(opDefFieldC, 0, V, K));
          end
          else
          begin
            if CompileCoverage then CovCountFieldValue(E.FieldInitializer, ElementStartOf(E));
            CompileFieldValue(E.FieldInitializer, V, UnicodeString(E.Name));
            EmitDecoratedFieldValue(D, V);
            Emit(Ins(opDefField, 0, V, NewIC(E.Name)));
          end;
          EmitDecoratedFieldExtra(D);
          FreeTo(V);
        end;
      cekAccessor:
        begin
          { a static auto-accessor's storage }
          D := DecoratedElement(Def, I);
          V := AllocReg;
          K := AllocReg;
          if E.IsComputed then
          begin
            LoadIdentInternal('%k' + UnicodeString(IntToStr(I)), K);
            CompileKeyedValue(E.FieldInitializer, V, K);
          end
          else CompileFieldValue(E.FieldInitializer, V, AccessorValueName(E));
          EmitDecoratedFieldValue(D, V);
          LoadIdentInternal(PrivKeyName(E.AccessorStorageName), K);
          Emit(Ins(opDefPrivField, 0, V, K));
          EmitDecoratedFieldExtra(D);
          FreeTo(V);
        end;
      cekStaticBlock:
        begin
          { its own function (its own var scope), called with this = the class }
          PendingNoArguments := True;
          PendingStaticBlock := True;
          T := CompileFunction('', NoParams, E.StaticBlockBody, False, True, False, False, False, False);
          C := AllocRegs(2);
          EmitClosure(C, T);
          Emit(Ins(opSetHome, C, 0, 0));
          Emit(Ins(opMov, C + 1, 0, 0));
          Emit(Ins(opCall, C, 0, 0));
          FreeTo(C);
        end;
    end;
  end;
end;

type
  { what a class has declared under one private name: its first declaration's kind and staticness, and how many
    declarations there are (two only for a getter and setter pair) }
  TPrivateDeclaration = record
    Kind: TGocciaClassElementKind;
    IsStatic: Boolean;
    Count: Integer;
  end;

{ ES2026 §15.7.1 Static Semantics: Early Errors of a ClassBody, for element E's private name: declared once, or as a
  getter and a setter of the same staticness. The names declared so far are kept by name, so that a class's n private
  names are checked in time in n, not n squared. }
procedure CheckPrivateDeclaration(Declared: TOrderedStringMap<TPrivateDeclaration>; const E: TGocciaClassElement;
  Coords: TGocciaSourceCoordinates; ClassNode: TGocciaASTNode);
var Prior: TPrivateDeclaration;
begin
  if Declared.TryGetValue(E.Name, Prior) then
  begin
    { a declared pair takes no third declaration, and a second one must pair with the first }
    if (Prior.Count > 1) or
       not (((E.Kind = cekGetter) and (Prior.Kind = cekSetter)) or ((E.Kind = cekSetter) and (Prior.Kind = cekGetter))) or
       (E.IsStatic <> Prior.IsStatic) then
      RaisePartEarlyError('Identifier ''#' + E.Name + ''' has already been declared', Coords, E.Key, E.StartOffset, E.EndOffset, ClassNode);
    Inc(Prior.Count);
    Declared[E.Name] := Prior;
    Exit;
  end;
  Prior.Kind := E.Kind;
  Prior.IsStatic := E.IsStatic;
  Prior.Count := 1;
  Declared.Add(E.Name, Prior);
end;

{ 15.7.1 Static Semantics: Early Errors of a ClassBody: element names, one constructor, private names declared once
  (a getter and a setter of the same staticness may share one) }
procedure CheckClassElements(Def: TGocciaClassDefinition; ClassNode: TGocciaASTNode);
var I, Ctors, SecondCtorIdx: Integer; E: TGocciaClassElement; Coords: TGocciaSourceCoordinates;
  Declared: TOrderedStringMap<TPrivateDeclaration>;
begin
  if ClassNode <> nil then Coords := ClassNode.Span.Coordinates else Coords := nil;
  Ctors := 0;
  SecondCtorIdx := -1;
  Declared := TOrderedStringMap<TPrivateDeclaration>.Create;
  try
    for I := 0 to High(Def.FElements) do
    begin
      CheckCompileLimitsNow;   { a class's elements are as many as its source has: a look at the run's limits for each }
      E := Def.FElements[I];
      if E.Kind = cekStaticBlock then Continue;
      if E.IsPrivate then
      begin
        if E.Name = 'constructor' then
          RaisePartEarlyError('Classes may not have a private field named ''#constructor''', Coords, E.Key, E.StartOffset, E.EndOffset, ClassNode);
        CheckPrivateDeclaration(Declared, E, Coords, ClassNode);
        Continue;
      end;
      if E.IsComputed then Continue;
      if (E.Kind = cekField) and (E.Name = 'constructor') then
        RaisePartEarlyError('Classes may not have a field named ''constructor''', Coords, E.Key, E.StartOffset, E.EndOffset, ClassNode);
      if E.IsStatic and (E.Name = 'prototype') and (E.Kind <> cekStaticBlock) then
        RaisePartEarlyError('Classes may not have a static property named ''prototype''', Coords, E.Key, E.StartOffset, E.EndOffset, ClassNode);
      if not E.IsStatic and (E.Name = 'constructor') then
      begin
        if (E.Kind in [cekGetter, cekSetter, cekAccessor]) or ((E.Kind = cekMethod) and (E.IsGenerator or E.IsAsync)) then
          RaisePartEarlyError('Class constructor may not be an accessor, a generator or async', Coords, E.Key, E.StartOffset, E.EndOffset, ClassNode);
        if E.Kind = cekMethod then
        begin
          Inc(Ctors);
          if Ctors = 2 then SecondCtorIdx := I;
        end;
      end;
    end;
  finally
    Declared.Free;
  end;
  if Ctors > 1 then
  begin
    E := Def.FElements[SecondCtorIdx];
    RaisePartEarlyError('A class may only have one constructor', Coords, E.Key, E.StartOffset, E.EndOffset, ClassNode);
  end;
  for I := 0 to High(Def.FFieldOrder) do
  begin
    if not Def.FFieldOrder[I].IsPrivate and not Def.FFieldOrder[I].IsComputed and
       not Def.FFieldOrder[I].IsAutoAccessorStorage and (Def.FFieldOrder[I].Name = 'constructor') then
      RaisePartEarlyError('Classes may not have a field named ''constructor''', Coords, Def.FFieldOrder[I].Key,
        Def.FFieldOrder[I].StartOffset, Def.FFieldOrder[I].EndOffset, ClassNode);
    if Def.FFieldOrder[I].IsPrivate and (Def.FFieldOrder[I].Name = 'constructor') then
      RaisePartEarlyError('Classes may not have a private field named ''#constructor''', Coords, Def.FFieldOrder[I].Key,
        Def.FFieldOrder[I].StartOffset, Def.FFieldOrder[I].EndOffset, ClassNode);
  end;
end;

procedure TCompiler.ClassHeadExprTo(E: TGocciaExpression; Dest: Integer);
var Scan: TSuspendScan; Suspends: Boolean; T: PFuncTemplate; Base: Integer; NoP: TGocciaParameterArray;
begin
  if FS.Tpl^.IsStrict then begin ExprTo(E, Dest); Exit; end;
  Scan := TSuspendScan.Create;
  try
    Scan.VisitChild(E);
    Suspends := Scan.Found;
  finally
    Scan.Free;
  end;
  { a yield or await belongs to the enclosing function: left as it is }
  if Suspends then begin ExprTo(E, Dest); Exit; end;
  SetLength(NoP, 0);
  PendingStrict := 1;
  T := CompileFunction('', NoP, E, True, False, False, False, False, False);
  Base := AllocReg;
  AllocReg;
  EmitClosure(Base, T);
  Emit(Ins(opLoadUndef, Base + 1, 0, 0));
  Emit(Ins(opCall, Base, 0, 0));
  if Dest <> Base then Emit(Ins(opMov, Dest, Base, 0));
  FreeTo(Base);
end;

procedure TCompiler.CompileClass(Def: TGocciaClassDefinition; ClassNode: TGocciaASTNode; Dest: Integer; const NameHint: UnicodeString);
var Base, Ctor, Proto, Parent, Tmp, I, R, KeyReg, Target: Integer; CtorMethod: TGocciaClassMethod; T: PFuncTemplate;
  Derived: Boolean; NoParams: TGocciaParameterArray; Self_: Integer; E: TGocciaClassElement;
  PrivNames: TOrderedStringMap<Boolean>; Name, CName: UnicodeString; CtorT: PFuncTemplate; Decorated: Boolean; DecReg, IterBase: Integer;
  NameRegP1: Integer;
  procedure AddPriv(const N: string);
  begin
    { Add keeps a name already there where it was }
    if N <> '' then PrivNames.Add(N, True);
  end;
begin
  { 15.7.1: all of a class, its name included, is strict mode code }
  if (Def.Name = 'yield') or (Def.Name = 'let') or (Def.Name = 'static') or (Def.Name = 'implements') or
     (Def.Name = 'interface') or (Def.Name = 'package') or (Def.Name = 'private') or (Def.Name = 'protected') or
     (Def.Name = 'public') then
    RaiseNameEarlyError('Unexpected strict mode reserved word ''' + Def.Name + '''', Def.Name, ClassNode);
  NameRegP1 := PendingClassNameP1;
  PendingClassNameP1 := 0;
  Base := FS.FreeReg;
  PushScope;
  { 15.7.14 step 4: the class scope's binding of its name is uninitialized until the elements are defined (its
    heritage and computed keys see it in TDZ) }
  if Def.Name <> '' then
  begin
    DeclaringLexical := True;
    try
      Self_ := DeclareLocal(Def.Name, True, ClassNode);
    finally
      DeclaringLexical := False;
    end;
  end
  else Self_ := -1;
  Ctor := AllocReg;
  Proto := AllocReg;
  Parent := AllocReg;
  { the class's decorators are evaluated before its heritage }
  Decorated := ClassIsDecorated(Def);
  if Length(Def.FDecorators) > 0 then EvalDecorators(Def.FDecorators, '%cd', False);
  { the heritage sees the enclosing private names, not this class's }
  Derived := Assigned(Def.SuperClassExpression) or (Def.SuperClass <> '');
  if Derived then
  begin
    if Assigned(Def.SuperClassExpression) then ClassHeadExprTo(Def.SuperClassExpression, Parent)
    else LoadIdent(Def.SuperClass, Parent, ClassNode);
  end;
  { 15.7.1 early errors; ClassHeritage is a LeftHandSideExpression: an arrow only in parentheses }
  if Assigned(Def.SuperClassExpression) and (Def.SuperClassExpression is TGocciaArrowFunctionExpression) and
     not Def.SuperClassExpression.Parenthesized then
    RaiseEarlyError('Unexpected token: an arrow function is not a class heritage', Def.SuperClassExpression);
  CheckClassElements(Def, ClassNode);
  { the private environment: a fresh key per private name, in the order the class first names it; a map keyed by
    name with exact code-unit equality, so that a class's n private names take time in n, not n squared }
  PrivNames := TOrderedStringMap<Boolean>.Create;
  try
    for I := 0 to High(Def.FElements) do
    begin
      CheckCompileLimitsNow;   { a class's elements are as many as its source has: a look at the run's limits for each }
      if Def.FElements[I].IsPrivate then AddPriv(Def.FElements[I].Name);
      if Def.FElements[I].Kind = cekAccessor then AddPriv(Def.FElements[I].AccessorStorageName);
    end;
    for I := 0 to High(Def.FFieldOrder) do
    begin
      CheckCompileLimitsNow;
      if Def.FFieldOrder[I].IsPrivate then AddPriv(Def.FFieldOrder[I].Name);
    end;
    { nothing is removed, so every entry index holds a name }
    for I := 0 to PrivNames.EntryCount - 1 do
    begin
      R := DeclareLocalInternal(PrivKeyName(PrivNames.KeyAtEntry(I)), True);
      Emit(Ins(opNewPrivName, R, 0, AtomConst('#' + PrivNames.KeyAtEntry(I))));
    end;
  finally
    PrivNames.Free;
  end;
  if Decorated then
  begin
    DecReg := DeclareLocalInternal('%dec', False);
    Emit(Ins(opLoadUndef, DecReg, 0, 0));
  end
  else DecReg := -1;
  { the constructor }
  CtorMethod := nil;
  if Def.Methods.TryGetValue('constructor', CtorMethod) then ;
  SetLength(NoParams, 0);
  { 15.7.15: an anonymous class is named by its binding (NamedEvaluation) }
  if Def.Name = '' then CName := NameHint else CName := UnicodeString(Def.Name);
  if Assigned(CtorMethod) then
  begin
    if CompileCoverage then CovFunctionNote(CtorMethod.Span, ElementStart(Def, CtorMethod, 'constructor'), '');
    T := CompileFunction(CName, CtorMethod.Parameters, CtorMethod.Body, False, True, True, Derived, False, False,
      TGocciaClassDefinition(nil));
  end
  else if Derived then
  begin
    SetLength(NoParams, 1);
    FillChar(NoParams[0], SizeOf(NoParams[0]), 0);
    NoParams[0].Name := '%args';
    NoParams[0].IsRest := True;
    DefaultSuperForward := True;
    T := CompileFunction(CName, NoParams, nil, False, True, True, Derived, False, False, nil);
    SetLength(NoParams, 0);
  end
  else
    T := CompileFunction(CName, NoParams, nil, False, True, True, Derived, False, False, nil);
  CtorT := T;
  { 20.2.3.5 Function.prototype.toString of a class: the class's source text }
  T^.SourceRange := Def.SourceRange;
  EmitClosure(Ctor, T);
  if Derived then Emit(Ins(opClassSetup, Ctor, Parent, 1))
  else Emit(Ins(opClassSetup, Ctor, Parent, 0));
  if NameRegP1 > 0 then Emit(Ins(opSetFnName, Ctor, NameRegP1 - 1, 0));
  Emit(Ins(opGetProp, Proto, Ctor, NewIC('prototype')));
  { the elements, in source order: methods and accessors are defined, computed keys evaluated }
  for I := 0 to High(Def.FElements) do
  begin
    CheckCompileLimitsNow;   { a class's elements are as many as its source has: a look at the run's limits for each }
    E := Def.FElements[I];
    if E.IsStatic then Target := Ctor else Target := Proto;
    { an element's decorators are evaluated before its key }
    if Length(E.Decorators) > 0 then EvalDecorators(E.Decorators, '%d' + UnicodeString(IntToStr(I)) + '_', True);
    IterBase := FS.FreeReg;
    case E.Kind of
      cekMethod, cekGetter, cekSetter, cekAccessor:
        begin
          if (E.Kind = cekMethod) and not E.IsStatic and not E.IsComputed and not E.IsPrivate and
             (E.Name = 'constructor') then Continue;
          if (E.Kind = cekAccessor) and E.IsPrivate then Continue;   { a private auto-accessor is its storage }
          if E.IsPrivate then
          begin
            R := DeclareLocalInternal('%m' + IntToStr(I), True);
            case E.Kind of
              cekMethod:
                begin
                  T := ProfAt(E.MethodNode).Returning(E.MethodNode.ReturnType).CompileFunction(PrivKeyName(E.Name), E.MethodNode.Parameters, E.MethodNode.Body, False,
                    True, False, False, E.MethodNode.IsGenerator, E.MethodNode.IsAsync);
                  T^.SourceRange := E.MethodNode.SourceRange;
                end;
              cekGetter:
                begin
                  T := Returning(E.GetterNode.ReturnType).CompileFunction('get ' + PrivKeyName(E.Name), NoParams, E.GetterNode.Body, False, True,
                    False, False, False, False);
                  T^.SourceRange := E.GetterNode.SourceRange;
                end;
            else
              T := CompileFunction('set ' + PrivKeyName(E.Name), E.SetterNode.Parameters, E.SetterNode.Body, False,
                True, False, False, False, False);
              T^.SourceRange := E.SetterNode.SourceRange;
            end;
            EmitClosure(R, T);
            Emit(Ins(opSetHome, R, Target, 0));
            Continue;
          end;
          KeyReg := -1;
          Name := UnicodeString(E.Name);
          if E.IsComputed then
          begin
            { a decorated element's key is kept for its decorators' context }
            if (Length(E.Decorators) > 0) or (E.Kind = cekAccessor) then
              KeyReg := DeclareLocalInternal('%k' + UnicodeString(IntToStr(I)), True)
            else KeyReg := AllocReg;
            ClassHeadExprTo(E.ComputedKeyExpression, KeyReg);
            Emit(Ins(opToPropKey, KeyReg, KeyReg, 0));
            Name := '';
          end;
          IterBase := FS.FreeReg;
          Tmp := AllocReg;
          if E.Kind = cekMethod then
          begin
            if CompileCoverage then CovFunctionNote(E.MethodNode.Span, ElementStartOf(E), '');
            T := ProfAt(E.MethodNode).Returning(E.MethodNode.ReturnType).CompileFunction(Name, E.MethodNode.Parameters, E.MethodNode.Body, False, True, False, False,
              E.MethodNode.IsGenerator, E.MethodNode.IsAsync);
            T^.SourceRange := E.MethodNode.SourceRange;
            EmitClosure(Tmp, T);
            if KeyReg >= 0 then Emit(Ins(opSetFnName, Tmp, KeyReg, 0));
            if KeyReg >= 0 then Emit(Ins(opDefMethodC, Target, Tmp, KeyReg))
            else Emit(Ins(opDefMethod, Target, Tmp, AtomConst(Name)));
          end;
          CovMute := E.Kind = cekAccessor;
          if E.Kind in [cekGetter, cekAccessor] then
          begin
            if CompileCoverage and (E.Kind = cekGetter) then CovFunctionNote(E.GetterNode.Span, ElementStartOf(E), '');
            if KeyReg < 0 then T := Returning(E.GetterNode.ReturnType).CompileFunction('get ' + Name, NoParams, E.GetterNode.Body, False, True, False,
              False, False, False)
            else T := Returning(E.GetterNode.ReturnType).CompileFunction('', NoParams, E.GetterNode.Body, False, True, False, False, False, False);
            T^.SourceRange := E.GetterNode.SourceRange;
            EmitClosure(Tmp, T);
            if KeyReg >= 0 then Emit(Ins(opSetFnName, Tmp, KeyReg, 1));
            { GocciaScript's auto-accessor is an enumerable property }
            if KeyReg >= 0 then
            begin
              if E.Kind = cekAccessor then Emit(Ins(opDefGetterC, Target, Tmp, KeyReg or DEF_ACCESSORC_ENUM))
              else Emit(Ins(opDefGetterC, Target, Tmp, KeyReg));
            end
            else
            begin
              if E.Kind = cekAccessor then Emit(Ins(opDefGetter, Target, Tmp, CheckedAtomConst(Name, MAX_C_SIGNED_INDEX) or DEF_ACCESSOR_ENUM))
              else Emit(Ins(opDefGetter, Target, Tmp, CheckedAtomConst(Name, MAX_C_SIGNED_INDEX)));
            end;
          end;
          if E.Kind in [cekSetter, cekAccessor] then
          begin
            if CompileCoverage and (E.Kind = cekSetter) then CovFunctionNote(E.SetterNode.Span, ElementStartOf(E), '');
            if KeyReg < 0 then T := CompileFunction('set ' + Name, E.SetterNode.Parameters, E.SetterNode.Body, False,
              True, False, False, False, False)
            else T := CompileFunction('', E.SetterNode.Parameters, E.SetterNode.Body, False, True, False, False,
              False, False);
            T^.SourceRange := E.SetterNode.SourceRange;
            EmitClosure(Tmp, T);
            if KeyReg >= 0 then Emit(Ins(opSetFnName, Tmp, KeyReg, 2));
            if KeyReg >= 0 then Emit(Ins(opDefSetterC, Target, Tmp, KeyReg))
            else Emit(Ins(opDefSetter, Target, Tmp, CheckedAtomConst(Name, MAX_C_SIGNED_INDEX)));
          end;
          CovMute := False;
          if (KeyReg >= 0) and (Length(E.Decorators) = 0) and (E.Kind <> cekAccessor) then FreeTo(KeyReg)
          else FreeTo(IterBase);
        end;
      cekField:
        if E.IsComputed then
        begin
          { ClassFieldDefinitionEvaluation: the key now, the value at initialization }
          R := DeclareLocalInternal('%k' + IntToStr(I), True);
          ClassHeadExprTo(E.ComputedKeyExpression, R);
          Emit(Ins(opToPropKey, R, R, 0));
        end;
    end;
  end;
  if Checking then CompileErasedMembers(Def, Derived);
  { the elements' decorators, once the elements are defined; then the initializers static method decorators added }
  if Decorated then
  begin
    R := AllocRegs(3);
    Emit(Ins(opMov, R, Ctor, 0));
    if Derived then Emit(Ins(opMov, R + 1, Parent, 0)) else Emit(Ins(opLoadUndef, R + 1, 0, 0));
    if NameRegP1 > 0 then Emit(Ins(opMov, R + 2, NameRegP1 - 1, 0)) else LoadString(CName, R + 2);
    EmitIntrinsic(INTRINSIC_DEC_BEGIN, R, 3);
    Emit(Ins(opMov, DecReg, R, 0));
    FreeTo(R);
    for I := 0 to High(Def.FElements) do
      if Length(Def.FElements[I].Decorators) > 0 then ApplyElementDecorators(Def, I);
    R := AllocReg;
    Emit(Ins(opMov, R, DecReg, 0));
    EmitIntrinsic(INTRINSIC_DEC_STATIC, R, 1);
    FreeTo(R);
  end;
  { the class binding is initialized once the elements are defined }
  if Self_ >= 0 then Emit(Ins(opMov, Self_, Ctor, 0));
  if Self_ >= 0 then MarkInitialized(Def.Name);
  if ClassHasInstanceInit(Def) then
  begin
    PendingInitStatic := False;
    PendingNoArguments := True;
    T := CompileFunction('<instance_members_initializer>', NoParams, nil, False, True, False, False, False, False, Def);
    CtorT^.FieldInit := T;
    Tmp := AllocReg;
    EmitClosure(Tmp, T);
    Emit(Ins(opClassField, Ctor, Tmp, 0));
    FreeTo(Tmp);
  end;
  { static private methods, then static fields and blocks }
  Tmp := AllocReg;
  EmitPrivateMethods(Def, Ctor, True);
  FreeTo(Tmp);
  if ClassHasStaticInit(Def) then
  begin
    PendingInitStatic := True;
    PendingNoArguments := True;
    T := CompileFunction('<static_initializer>', NoParams, nil, False, True, False, False, False, False, Def);
    Tmp := AllocRegs(2);
    EmitClosure(Tmp, T);
    Emit(Ins(opSetHome, Tmp, Ctor, 0));
    Emit(Ins(opMov, Tmp + 1, Ctor, 0));
    Emit(Ins(opCall, Tmp, 0, 0));
    FreeTo(Tmp);
  end;
  { then the class's decorators, its last first: the class they leave is the class binding's value too, and the
    initializers they added run }
  if Decorated then
  begin
    for I := High(Def.FDecorators) downto 0 do
    begin
      R := AllocRegs(2);
      Emit(Ins(opMov, R, DecReg, 0));
      LoadIdentInternal('%cd' + UnicodeString(IntToStr(I)), R + 1);
      EmitIntrinsic(INTRINSIC_DEC_CLASS, R, 2);
      FreeTo(R);
    end;
    R := AllocReg;
    Emit(Ins(opMov, R, DecReg, 0));
    EmitIntrinsic(INTRINSIC_DEC_FINISH, R, 1);
    Emit(Ins(opMov, Ctor, R, 0));
    if Self_ >= 0 then Emit(Ins(opMov, Self_, Ctor, 0));
    Emit(Ins(opMov, R, DecReg, 0));
    EmitIntrinsic(INTRINSIC_DEC_CLASS_INITS, R, 1);
    FreeTo(R);
  end;
  if Dest <> Ctor then Emit(Ins(opMov, Dest, Ctor, 0));
  { leave the class scope; Dest (below Base, or Ctor's own register when Dest = Ctor is impossible) keeps the class }
  FreeTo(Base);
  Dec(FS.ScopeCount);
  for I := 0 to FS.Scopes[FS.ScopeCount].Count - 1 do
    if FS.Scopes[FS.ScopeCount].Bindings[I].Reg < Length(FS.VarRegs) then
      Dec(FS.VarRegs[FS.Scopes[FS.ScopeCount].Bindings[I].Reg]);
  if FS.Scopes[FS.ScopeCount].Captured then Emit(Ins(opClose, FS.Scopes[FS.ScopeCount].BaseReg, 0, 0));
  FS.FreeReg := FS.Scopes[FS.ScopeCount].BaseReg;
  FS.Scopes[FS.ScopeCount].Free;
end;

{ 14.6 / 14.7: the body of an if or a loop is a Statement, not a declaration; B.3.3 lets a plain function
  declaration be an if clause in non-strict code (IfClause = True) }
procedure CheckStatementBody(S: TGocciaASTNode; IfClause, Strict: Boolean);
begin
  if S = nil then Exit;
  if (S is TGocciaClassDeclaration) or
     ((S is TGocciaVariableDeclaration) and not TGocciaVariableDeclaration(S).IsVar) or
     ((S is TGocciaDestructuringDeclaration) and not TGocciaDestructuringDeclaration(S).IsVar) or
     (S is TGocciaUsingDeclaration) or (S is TGocciaEnumDeclaration) or
     { a namespace that runs binds its name as let does (TypeScript's TS1235); one of types alone is erased }
     ((S is TGocciaNamespaceDeclaration) and TGocciaNamespaceDeclaration(S).IsInstantiated) then
    RaiseEarlyError('Lexical declaration cannot appear in a single-statement context', S);
  if S is TGocciaFunctionDeclaration then
    if not IfClause or Strict or TGocciaFunctionDeclaration(S).FunctionExpression.IsAsync or
       TGocciaFunctionDeclaration(S).FunctionExpression.IsGenerator or (TGocciaStatement(S).LabelCount > 0) then
      RaiseEarlyError('In strict mode code or a loop body, functions can only be declared at top level or inside a block', S);
end;

{ 15.5.1 a YieldExpression is an AssignmentExpression: as the operand of a unary or binary operator or as a
  conditional's test (unparenthesized) it is a SyntaxError. The parser rejects each of these with a position;
  this guards a tree built another way }
procedure NoBareYield(E: TGocciaExpression);
begin
  if (E is TGocciaYieldExpression) and not E.Parenthesized then
    RaiseEarlyError('Unexpected yield expression here', E);
end;

procedure TCompiler.CompileBinary(E: TGocciaBinaryExpression; Dest: Integer);
var Save, L, R: Integer; J: Integer; Op: TOp; V: TValue;
  OwnChain: Boolean; SavedActive: Boolean; SavedBranch, SavedNext: Integer;
  { an operand of a logical chain: under coverage a leaf (anything but a logical expression, whatever its operator)
    counts its own path of the chain's one branch just before it is evaluated; a logical operand continues the chain }
  procedure Operand(X: TGocciaExpression);
  begin
    if not CovChainActive or CovPathIgnored(X) then begin ExprTo(X, Dest); Exit; end;
    if (X is TGocciaBinaryExpression) and (TGocciaBinaryExpression(X).Operator in [gttAnd, gttOr, gttNullishCoalescing]) then
    begin
      CovInnerLogical := True;
      ExprTo(X, Dest);
      CovInnerLogical := False;
    end
    else
    begin
      CovPath(CovChainBranch, CovChainNext);
      Inc(CovChainNext);
      ExprTo(X, Dest);
    end;
  end;
  procedure ShortCircuit(JumpOp: TOp);
  begin
    Operand(E.Left);
    J := EmitJ(JumpOp, Dest, 0);
    Operand(E.Right);
    PatchHere(J);
  end;
  { Istanbul's binary-expr branch: one per maximal chain of &&, || and ??, a path per leaf, in source order }
  procedure BeginChain;
  var Leaves: TList<TGocciaExpression>; Locs: TGocciaCoverageLocArray; I: Integer;
    procedure Collect(X: TGocciaExpression);
    begin
      if CovPathIgnored(X) then Exit;
      if (X is TGocciaBinaryExpression) and (TGocciaBinaryExpression(X).Operator in [gttAnd, gttOr, gttNullishCoalescing]) then
      begin
        Collect(TGocciaBinaryExpression(X).Left);
        Collect(TGocciaBinaryExpression(X).Right);
      end
      else Leaves.Add(X);
    end;
  begin
    Leaves := TList<TGocciaExpression>.Create;
    try
      Collect(E);
      SetLength(Locs, Leaves.Count);
      for I := 0 to Leaves.Count - 1 do Locs[I] := CovLocOf(Leaves[I]);
      CovChainBranch := CovBranch('binary-expr', CovLocOf(E), Locs);
    finally
      Leaves.Free;
    end;
    CovChainNext := 0;
    CovChainActive := CovChainBranch >= 0;
  end;
begin
  NoBareYield(E.Left);
  NoBareYield(E.Right);
  if (E.Operator = gttIn) and (E.Left is TGocciaPrivateIdentifierExpression) then
  begin
    { ES2026 §13.10.1 RelationalExpression : PrivateIdentifier in ShiftExpression }
    Save := FS.FreeReg;
    R := AllocReg;
    ExprTo(E.Right, R);
    L := AllocReg;
    LoadIdent(PrivKeyName(TGocciaPrivateIdentifierExpression(E.Left).Name), L, E.Left);
    Emit(Ins(opPrivIn, Dest, R, L));
    FreeTo(Save);
    Exit;
  end;
  if (E.Operator in [gttAnd, gttOr, gttNullishCoalescing]) and IsVarReg(Dest) then
  begin
    Save := FS.FreeReg;
    R := AllocReg;
    CompileBinary(E, R);
    Emit(Ins(opMov, Dest, R, 0));
    FreeTo(Save);
    Exit;
  end;
  if E.Operator in [gttAnd, gttOr, gttNullishCoalescing] then
  begin
    OwnChain := False;
    if CompileCoverage then
    begin
      if CovInnerLogical then CovInnerLogical := False
      else
      begin
        SavedActive := CovChainActive;
        SavedBranch := CovChainBranch;
        SavedNext := CovChainNext;
        OwnChain := True;
        if CovOnNode(E) then BeginChain else CovChainActive := False;
      end;
    end;
    case E.Operator of
      gttAnd: ShortCircuit(opJF);
      gttOr: ShortCircuit(opJT);
    else ShortCircuit(opJNotNullish);
    end;
    if OwnChain then
    begin
      CovChainActive := SavedActive;
      CovChainBranch := SavedBranch;
      CovChainNext := SavedNext;
    end;
    Exit;
  end;
  Save := FS.FreeReg;
  Op := BinOpFor(E.Operator);
  { the right operand looked at for a constant immediate }
  if Prof <> nil then Prof.Count(ccConstantEvaluationVisits);
  { x + small int }
  if (Op in [opAdd, opSub]) and (E.Right is TGocciaLiteralExpression) and
     (TGocciaLiteralExpression(E.Right).Kind = lkNumber) then
  begin
    V := MkNumber(TGocciaLiteralExpression(E.Right).NumberValue);
    { the constant proved an exact small integer, or not }
    if Prof <> nil then Prof.Count(ccNumberProofVisits);
    { x - 0 stays a subtraction: as an add of the negated immediate, -0 - 0 would give +0 }
    if IsInt(V) and (Abs(IntOf(V)) < 4000000) and ((Op = opAdd) or (IntOf(V) <> 0)) then
    begin
      L := ExprAny(E.Left);
      if Op = opAdd then Emit(Ins(opAddI, Dest, L, IntOf(V))) else Emit(Ins(opSubI, Dest, L, -IntOf(V)));
      FreeTo(Save);
      Exit;
    end;
  end;
  { x op k for the bitwise and shift operators and an int32 literal k }
  if (Op in [opBitAnd, opBitOr, opBitXor, opShl, opShr, opUShr]) and (E.Right is TGocciaLiteralExpression) and
     (TGocciaLiteralExpression(E.Right).Kind = lkNumber) then
  begin
    V := MkNumber(TGocciaLiteralExpression(E.Right).NumberValue);
    if IsInt(V) and (IntOf(V) >= -8388608) and (IntOf(V) < 8388608) then
    begin
      L := ExprAny(E.Left);
      case Op of
        opBitAnd: Emit(Ins(opBitAndI, Dest, L, IntOf(V)));
        opBitOr: Emit(Ins(opBitOrI, Dest, L, IntOf(V)));
        opBitXor: Emit(Ins(opBitXorI, Dest, L, IntOf(V)));
        opShl: Emit(Ins(opShlI, Dest, L, IntOf(V)));
        opShr: Emit(Ins(opShrI, Dest, L, IntOf(V)));
      else Emit(Ins(opUShrI, Dest, L, IntOf(V)));
      end;
      FreeTo(Save);
      Exit;
    end;
  end;
  L := ExprAny(E.Left);
  { a variable's register is read in place: copy it first when the right operand may change it
    (x + (x = 1), node !== (node = node.unwrap()), x + f() with f assigning x, x + o.g with a getter assigning
    a captured x) }
  if (L < Save) and OperandMayChange(L, E.Right) then
  begin
    R := AllocReg;
    Emit(Ins(opMov, R, L, 0));
    L := R;
  end;
  R := ExprAny(E.Right);
  Emit(Ins(Op, Dest, L, R));
  FreeTo(Save);
end;

{ the parser closes a parenthesized optional chain, (a?.b), in a one-element sequence, so that what follows the
  parentheses is no part of the chain. The parentheses keep the reference (13.2.9.2): this is the chain in them,
  and E itself when it is no such sequence }
function ChainInParentheses(E: TGocciaExpression): TGocciaExpression;
begin
  Result := E;
  if (E is TGocciaSequenceExpression) and (TGocciaSequenceExpression(E).Expressions.Count = 1) then
    Result := TGocciaSequenceExpression(E).Expressions[0];
end;

procedure TCompiler.CompileUnary(E: TGocciaUnaryExpression; Dest: Integer);
var Save, ObjSave, R, K, J: Integer; Operand: TGocciaExpression; M: TGocciaMemberExpression;
  WEnds, SavedJ: TJumpList;
begin
  NoBareYield(E.Operand);
  Save := FS.FreeReg;
  case E.Operator of
    gttNot: begin R := ExprAny(E.Operand); Emit(Ins(opNot, Dest, R, 0)); end;
    gttMinus:
      begin
        if (E.Operand is TGocciaLiteralExpression) and (TGocciaLiteralExpression(E.Operand).Kind = lkNumber) then
          LoadNumber(-TGocciaLiteralExpression(E.Operand).NumberValue, Dest)
        else begin R := ExprAny(E.Operand); Emit(Ins(opNeg, Dest, R, 0)); end;
      end;
    gttPlus: begin R := ExprAny(E.Operand); Emit(Ins(opToNum, Dest, R, 0)); end;
    gttBitwiseNot: begin R := ExprAny(E.Operand); Emit(Ins(opBitNot, Dest, R, 0)); end;
    gttTypeof:
      begin
        { typeof x reads the reference x: the same early errors (arguments in a field initializer, await, yield) }
        if E.Operand is TGocciaIdentifierExpression then CheckIdent(TGocciaIdentifierExpression(E.Operand).Name, E.Operand);
        if (E.Operand is TGocciaIdentifierExpression) and (WithCount > 0) and
           (WithsFor(TGocciaIdentifierExpression(E.Operand).Name, WithIdxScratch) > 0) then
        begin
          { typeof through with objects: the static fallback stays the unresolvable-safe typeof }
          EmitWithChain(TGocciaIdentifierExpression(E.Operand).Name, Dest, -1, WEnds);
          J := WithCount;
          WithCount := 0;
          try
            R := FS.FreeReg; AllocReg;
            if not ResolveLocal(FS, TGocciaIdentifierExpression(E.Operand).Name, K) and
               (ResolveUpval(FS, TGocciaIdentifierExpression(E.Operand).Name) < 0) and
               (not ModImportsVisible or (ModImportSlot(TGocciaIdentifierExpression(E.Operand).Name) < 0)) and
               not ((TGocciaIdentifierExpression(E.Operand).Name = 'arguments') and ArgumentsBound) then
              Emit(Ins(opTypeofGlobal, Dest, 0, NewIC(TGocciaIdentifierExpression(E.Operand).Name)))
            else begin LoadIdentStatic(TGocciaIdentifierExpression(E.Operand).Name, R, E.Operand); Emit(Ins(opTypeof, Dest, R, 0)); end;
            FreeTo(R);
          finally
            WithCount := J;
          end;
          K := EmitJ(opJmp, 0, 0);
          for J := 0 to High(WEnds) do PatchHere(WEnds[J]);
          Emit(Ins(opTypeof, Dest, Dest, 0));
          PatchHere(K);
        end
        else if (E.Operand is TGocciaIdentifierExpression) and not ResolveLocal(FS, TGocciaIdentifierExpression(E.Operand).Name, R)
           and (ResolveUpval(FS, TGocciaIdentifierExpression(E.Operand).Name) < 0) and
           (not ModImportsVisible or (ModImportSlot(TGocciaIdentifierExpression(E.Operand).Name) < 0)) and
           { a function's arguments object (no binding of the name, ArgumentsBound) }
           not ((TGocciaIdentifierExpression(E.Operand).Name = 'arguments') and ArgumentsBound) then
          Emit(Ins(opTypeofGlobal, Dest, 0, NewIC(TGocciaIdentifierExpression(E.Operand).Name)))
        else begin R := ExprAny(E.Operand); Emit(Ins(opTypeof, Dest, R, 0)); end;
      end;
    gttVoid: begin ExprAny(E.Operand); Emit(Ins(opLoadUndef, Dest, 0, 0)); end;
    gttDelete:
      begin
        { parentheses around the operand keep its reference, those around an optional chain too }
        Operand := ChainInParentheses(E.Operand);
        if Operand is TGocciaPrivateMemberExpression then
          RaiseEarlyError('Private fields can not be deleted', Operand)
        else if (Operand is TGocciaMemberExpression) and (TGocciaMemberExpression(Operand).ObjectExpr is TGocciaSuperExpression) then
        begin
          { 13.5.1.2 step 5.a: the reference is evaluated, then a super reference is a ReferenceError }
          M := TGocciaMemberExpression(Operand);
          if M.Computed then EvalSuperRef('', M.PropertyExpression, R, K, M.ObjectExpr) else EvalSuperRef(M.PropertyName, nil, R, K, M.ObjectExpr);
          Emit(Ins(opThrowConst, 0, 1, 0));
        end
        else if Operand is TGocciaMemberExpression then
        begin
          { the operand ends an optional chain: a short-circuit makes the delete true (13.5.1.2 step 2) }
          M := TGocciaMemberExpression(Operand);
          ChainLink := False;
          ChainBegin(SavedJ);
          ChainObject(M.ObjectExpr);
          ObjSave := FS.FreeReg;
          R := ExprAny(M.ObjectExpr);
          ChainLink := False;
          if M.Optional then ChainAdd(EmitJ(opJNullish, R, 0));
          if M.Computed then
          begin
            { 13.5.1.2 / 13.3.2.1: the object is read before the key evaluates; a variable's register the key may
              change is copied, as a computed read's is }
            if (R < ObjSave) and OperandMayChange(R, M.PropertyExpression) then
            begin
              K := AllocReg;
              Emit(Ins(opMov, K, R, 0));
              R := K;
            end;
            K := ExprAny(M.PropertyExpression);
            Emit(Ins(opDelElem, Dest, R, K));
          end
          else
            Emit(Ins(opDelProp, Dest, R, AtomConst(M.PropertyName)));
          J := ChainLand;
          if J >= 0 then
          begin
            Emit(Ins(opLoadTrue, Dest, 0, 0));
            PatchHere(J);
          end;
          ChainJumps := SavedJ;
        end
        else if Operand is TGocciaIdentifierExpression then
          CompileDeleteIdent(TGocciaIdentifierExpression(Operand).Name, Dest)
        else
        begin
          { not a reference: evaluated for its effects, then true }
          ExprTo(Operand, Dest);
          Emit(Ins(opLoadTrue, Dest, 0, 0));
        end;
      end;
  else
    raise ECompileError.CreateFmt('unsupported unary operator %d', [Ord(E.Operator)]);
  end;
  FreeTo(Save);
end;

function TCompiler.CompileArgs(Args: TObjectList<TGocciaExpression>; Base: Integer; out Spread: Boolean;
  CallNode: TGocciaASTNode): Integer;
var I, R: Integer;
begin
  { GocciaScript's limit on one call's arguments, worded as its CLIs word it }
  if Args.Count > 65535 then RaiseLimitError('Too many arguments in one call: more than 65535', CallNode);
  Spread := False;
  for I := 0 to Args.Count - 1 do
    if Args[I] is TGocciaSpreadExpression then Spread := True;
  if not Spread then
  begin
    for I := 0 to Args.Count - 1 do
    begin
      R := AllocReg;
      ExprTo(Args[I], R);
    end;
    Exit(Args.Count);
  end;
  { spread: build one array in Base }
  R := AllocReg;
  Emit(Ins(opNewArr, R, 0, 0));
  for I := 0 to Args.Count - 1 do
  begin
    AllocReg;
    if Args[I] is TGocciaSpreadExpression then
    begin
      ExprTo(TGocciaSpreadExpression(Args[I]).Argument, R + 1);
      Emit(Ins(opArrSpread, R, R + 1, 0));
    end
    else
    begin
      ExprTo(Args[I], R + 1);
      Emit(Ins(opArrPush, R, R + 1, 0));
    end;
    FreeTo(R + 1);
  end;
  Result := -1;
end;

{ a call's callee or a template's tag E that is a property reference: its value goes to Base and its this value to
  Base + 1 (13.3.6.2 EvaluateCall). False, with nothing emitted, when E is none. A chain in parentheses
  ends at them: a short-circuit makes both undefined, and the call goes on to reject the value }
function TCompiler.CompileMethodRef(E: TGocciaExpression; Base: Integer): Boolean;
var Target: TGocciaExpression; M: TGocciaMemberExpression; P: TGocciaPrivateMemberExpression; K: Integer;
  SavedJ: TJumpList;
begin
  Target := ChainInParentheses(E);
  Result := (Target is TGocciaMemberExpression) or (Target is TGocciaPrivateMemberExpression);
  if not Result then Exit;
  if Target <> E then
  begin
    ChainLink := False;   { the parentheses start a chain of their own }
    ChainBegin(SavedJ);
  end;
  if Target is TGocciaPrivateMemberExpression then
  begin
    P := TGocciaPrivateMemberExpression(Target);
    ChainObject(P.ObjectExpr);
    ExprTo(P.ObjectExpr, Base + 1);
    ChainLink := False;
    if P.Optional then ChainAdd(EmitJ(opJNullish, Base + 1, 0));
    K := AllocReg;
    LoadIdent(PrivKeyName(P.PrivateName), K, P);
    Emit(Ins(opGetPriv, Base, Base + 1, K));
    FreeTo(K);
  end
  else
  begin
    M := TGocciaMemberExpression(Target);
    if M.ObjectExpr is TGocciaSuperExpression then
    begin
      LoadThis(Base + 1);
      if M.Computed then CompileSuperMember('', M.PropertyExpression, Base, M.ObjectExpr)
      else CompileSuperMember(M.PropertyName, nil, Base, M.ObjectExpr);
    end
    else if not M.Computed and not M.Optional and
       (((M.ObjectExpr is TGocciaIdentifierExpression) and PureRead(M.ObjectExpr)) or
        ((M.ObjectExpr is TGocciaThisExpression) and not FS.IsArrow)) then
    begin
      { a receiver in a register of its own: one instruction copies it to this and reads the method }
      K := ExprAny(M.ObjectExpr);
      NoteMemberPosition(M);
      Emit(Ins(opGetMethod, Base, K, NewIC(M.PropertyName)));
    end
    else
    begin
      ChainObject(M.ObjectExpr);
      ExprTo(M.ObjectExpr, Base + 1);
      ChainLink := False;
      if M.Optional then ChainAdd(EmitJ(opJNullish, Base + 1, 0));
      if M.Computed then
      begin
        K := AllocReg;
        ExprTo(M.PropertyExpression, K);
        NoteMemberPosition(M);
        Emit(Ins(opGetElem, Base, Base + 1, K));
        FreeTo(K);
      end
      else
      begin
        NoteMemberPosition(M);
        Emit(Ins(opGetProp, Base, Base + 1, NewIC(M.PropertyName)));
      end;
    end;
  end;
  if Target <> E then
  begin
    K := ChainLand;
    if K >= 0 then
    begin
      Emit(Ins(opLoadUndef, Base, 0, 0));
      Emit(Ins(opLoadUndef, Base + 1, 0, 0));
      PatchHere(K);
    end;
    ChainJumps := SavedJ;
  end;
end;

procedure TCompiler.CompileCall(E: TGocciaCallExpression; Dest: Integer);
var Base, Argc: Integer; Spread: Boolean; J: Integer; UndefThis: Boolean;
  Reuse: Boolean; EvalHint, EvalDescConst: Integer; F: TFuncState;
  IsLink: Boolean; SavedJ: TJumpList; Tail: Boolean;
begin
  if IsPreludeDefine(E) then
  begin
    CompilePreludeDefine(E, Dest);
    Exit;
  end;
  IsLink := ChainBegin(SavedJ);
  UndefThis := False;
  EvalHint := 0;
  EvalDescConst := 0;
  { a destination that is the newest temporary can be the call's base: the result lands in place, without a
    move (no part of the call expression can read a temporary it did not allocate) }
  Reuse := (Dest >= 1) and (Dest = FS.FreeReg - 1) and not IsVarReg(Dest);
  if Reuse then
  begin
    Base := Dest;
    AllocRegs(1);  { this }
  end
  else
  begin
    Base := FS.FreeReg;
    AllocRegs(2);  { callee, this }
  end;
  if CompileMethodRef(E.Callee, Base) then
    { obj.m(...), obj.#m(...), super.m(...): the value and its this are loaded }
  else if (E.Callee is TGocciaSuperExpression) and FS.IsArrow then
  begin
    { super(...) in an arrow: the enclosing derived constructor, its new.target and its this binding }
    F := FS;
    while (F.Parent <> nil) and F.IsArrow do F := F.Parent;
    if (F.CtorReg < 0) and not (F.IsEvalOuter and (F.Scopes[0].Find('%ctor') >= 0)) then
      RaiseEvalAware('''super'' keyword unexpected here', 'super()', E.Callee, F);
    F.CtorUsed := True;
    F.NewTargetUsed := True;
    LoadIdentInternal('%ctor', Base);
    LoadIdentInternal('%newtarget', Base + 1);
    Argc := CompileArgs(E.Arguments, Base + 2, Spread, E);
    { C: the this binding's upvalue (below MAX_UPVALS, so below the flag), with SUPER_UP_SPREAD when the arguments
      are one array in R[A + 2] }
    J := ResolveUpval(FS, '%this');
    if Spread then J := J or SUPER_UP_SPREAD;
    Emit(Ins(opSuperCallUp, Base, Argc, J));
    if Dest <> Base then Emit(Ins(opMov, Dest, Base, 0));
    if Reuse then FreeTo(Base + 1) else FreeTo(Base);
    ChainEnd(IsLink, SavedJ, Base);
    Exit;
  end
  else if E.Callee is TGocciaSuperExpression then
  begin
    { super(...): 15.7.1 a SyntaxError outside a derived class constructor (global eval code checks at run time) }
    if not (FS.Tpl^.IsClassCtor and FS.Tpl^.IsDerived) then
      RaiseEvalAware('''super'' keyword unexpected here', 'super()', E.Callee, FS);
    { 13.3.7.1 step 3: GetSuperConstructor before the arguments; IsConstructor after them (C 1: it is in
      R[A + 1]) }
    Emit(Ins(opLoadCallee, Base + 1, 0, 0));
    Emit(Ins(opSuperBase, Base + 1, Base + 1, 0));
    Argc := CompileArgs(E.Arguments, Base + 2, Spread, E);
    if Spread then Emit(Ins(opSuperCallV, Base, 0, 1)) else Emit(Ins(opSuperCall, Base, Argc, 1));
    if Dest <> Base then Emit(Ins(opMov, Dest, Base, 0));
    if Reuse then FreeTo(Base + 1) else FreeTo(Base);
    ChainEnd(IsLink, SavedJ, Base);
    Exit;
  end
  else if (E.Callee is TGocciaIdentifierExpression) and (WithCount > 0) and
          (WithsFor(TGocciaIdentifierExpression(E.Callee).Name, WithIdxScratch) > 0) then
  begin
    { a name resolved in a with object: the call's this is that object (14.11 / 9.1.1.2.10 WithBaseObject) }
    LoadIdentThis(TGocciaIdentifierExpression(E.Callee).Name, Base, Base + 1, True, E.Callee);
    UndefThis := False;
  end
  else
  begin
    ChainObject(E.Callee);
    ExprTo(E.Callee, Base);
    ChainLink := False;
    UndefThis := True;   { the call sets this to undefined (bit 40) }
  end;
  { a direct eval: a call of the identifier eval, whatever binding holds it (a parameter, a var, a with object or
    an eval environment): the call is direct when the value is %eval% (13.3.6.1 step 6) }
  if (E.Callee is TGocciaIdentifierExpression) and (TGocciaIdentifierExpression(E.Callee).Name = 'eval') and
     not E.Optional then
  begin
    { A: 2 global var declarations (non-strict Script top level), 1 a strict caller (19.2.1.1: the eval code is
      strict), 0 its declarations stay its own }
    if FS.Tpl^.IsStrict then EvalHint := 2
    else EvalHint := Ord((FS.Parent = nil) and (Goal in [1, 2])) * 2 + 1;
    { in function code the eval code gets the call site's bindings }
    if FS.Parent <> nil then EvalDescConst := CheckedAtomConst(BuildEvalDesc, MAX_C_INDEX - 1) + 1
    else if ((Goal in [0, 1, 2]) and TopLevelBlockBindings) or (Goal = 3) then
      { (a module's top level always: its this is undefined, and its imports are its names) }
      EvalDescConst := CheckedAtomConst(BuildEvalDescTop, MAX_C_INDEX - 1) + 1;
  end;
  if E.Optional then ChainAdd(EmitJ(opJNullish, Base, 0));
  Argc := CompileArgs(E.Arguments, Base + 2, Spread, E);
  { a call in tail position: bit 41 (a direct eval's PerformEval is no tail call, 13.3.6.1) }
  Tail := (EvalHint = 0) and IsTailCall(E);
  if EvalHint > 0 then
  begin
    Emit(Ins(opEvalHint, EvalHint - 1, 0, EvalDescConst));
    EvalHint := 0;
  end;
  NoteCallPosition(E.Callee, E.Optional);
  RecordCallSite(E.Callee);
  if Spread then Emit(Ins(opCallV, Base, 0, 0) or (QWord(Ord(UndefThis)) shl 40) or (QWord(Ord(Tail)) shl 41))
  else Emit(Ins(opCall, Base, Argc, 0) or (QWord(Ord(UndefThis)) shl 40) or (QWord(Ord(Tail)) shl 41));
  ChainEnd(IsLink, SavedJ, Base);
  if Dest <> Base then Emit(Ins(opMov, Dest, Base, 0));
  if Reuse then FreeTo(Base + 1) else FreeTo(Base);
end;

procedure TCompiler.CompileNew(E: TGocciaNewExpression; Dest: Integer);
var Base, Argc: Integer; Spread: Boolean;
begin
  Base := FS.FreeReg;
  AllocRegs(2);
  ExprTo(E.Callee, Base);
  Argc := CompileArgs(E.Arguments, Base + 2, Spread, E);
  NotePosition(E, False);   { a construction is located at its new }
  RecordCallSite(E.Callee);
  if Spread then Emit(Ins(opNewV, Base, 0, 0)) else Emit(Ins(opNew, Base, Argc, 0));
  if Dest <> Base then Emit(Ins(opMov, Dest, Base, 0));
  FreeTo(Base);
end;

procedure TCompiler.CompileSuperMember(const Key: UnicodeString; KeyExpr: TGocciaExpression; Dest: Integer;
  SuperNode: TGocciaASTNode);
var H, Save, K: Integer;
begin
  Save := FS.FreeReg;
  H := HomeRegister(SuperNode);
  if H < 0 then
  begin
    H := AllocReg;
    LoadIdentInternal('%home', H);
  end;
  { 13.3.7.1 step 2: GetThisBinding (a ReferenceError before super()) comes before the key expression }
  { opGetSuper reads this from register 0. In an arrow that holds the value the arrow was called with, which nothing
    reads: the enclosing function's this replaces it }
  if FS.IsArrow then LoadThis(0)
  else if InDerivedCtor then
  begin
    K := AllocReg;
    LoadThis(K);
  end;
  if Assigned(KeyExpr) then
  begin
    { the key's ToPropertyKey comes after GetSuperBase (13.3.7.3, 6.2.5.5 GetValue): opGetSuper does both }
    K := ExprAny(KeyExpr);
    Emit(Ins(opGetSuper, Dest, H, -1 - K));
  end
  else
    Emit(Ins(opGetSuper, Dest, H, SuperIC(Key)));
  FreeTo(Save);
end;

{ 13.3.7.1 a SuperProperty evaluated as a reference: this (GetThisBinding: a ReferenceError before super() in a
  derived constructor), then the key's value (ToPropertyKey comes with GetValue / PutValue), then GetSuperBase.
  Base and Base + 1 hold the base and this; KeyOp is the C operand of opGetSuperB / opSetSuperB (an IC index, or
  -1 - the key's register) }
procedure TCompiler.EvalSuperRef(const Key: UnicodeString; KeyExpr: TGocciaExpression; var Base, KeyOp: Integer;
  SuperNode: TGocciaASTNode);
var H, K: Integer;
begin
  Base := AllocRegs(2);
  LoadThis(Base + 1);
  if Assigned(KeyExpr) then
  begin
    K := AllocReg;
    ExprTo(KeyExpr, K);
    KeyOp := -1 - K;
  end
  else KeyOp := SuperIC(Key);
  H := HomeRegister(SuperNode);
  if H < 0 then
  begin
    H := AllocReg;
    LoadIdentInternal('%home', H);
  end;
  Emit(Ins(opSuperBase, Base, H, 0));
end;

{ the function just compiled (the newest child template) reads its home object (super) }
function TCompiler.LastChildUsesHome: Boolean;
var T: PFuncTemplate;
begin
  Result := False;
  if Length(FS.Tpl^.Children) = 0 then Exit;
  T := FS.Tpl^.Children[High(FS.Tpl^.Children)];
  Result := T^.HomeReg >= 0;
end;

{ 13.5.1.2 delete IdentifierReference (non-strict code): a with object's or the global object's property is
  deleted; a declarative binding is not (false); an unresolvable name gives true }
{ a store to N: when N is a parameter of its function, that function's arguments object (if any) would show the
  aliasing (10.4.4): ParamWritten }
{ arguments here is the nearest non-arrow function's own (10.2.11): a binding of that name outside that function
  (an outer function's var arguments) is shadowed by it }
function TCompiler.ImplicitArgumentsFirst: Boolean;
var F, G, BF: TFuncState; S: TScope; J: Integer;
begin
  Result := False;
  if not ProfileArgumentsObject then Exit;
  F := FS;
  while (F <> nil) and F.IsArrow do F := F.Parent;
  if (F = nil) or F.IsEvalOuter or ((F.Parent = nil) and (Goal <> 0)) then Exit;
  if not FindBinding('arguments', BF, S, J) then Exit;
  G := FS;
  while G <> F.Parent do
  begin
    if G = BF then Exit;   { the binding is the function's own (a var or parameter named arguments) or an arrow's }
    G := G.Parent;
  end;
  Result := True;
end;

procedure TCompiler.NoteWrite(const N: UnicodeString);
var F: TFuncState; S: TScope; J: Integer;
begin
  if not FindBinding(N, F, S, J) then Exit;
  if (S = F.Scopes[0]) and (S.Bindings[J].Reg >= 1) and (S.Bindings[J].Reg <= F.NParamRegs) then F.ParamWritten := True;
end;

function TCompiler.NoteWriteB(const N: UnicodeString): Boolean;
begin
  NoteWrite(N);
  Result := True;
end;

{ the name arguments is a function's arguments object binding here (as LoadIdentStatic resolves it) }
function TCompiler.ArgumentsBound: Boolean;
var F: TFuncState;
begin
  { a restricted profile without compat-arguments-object binds no implicit arguments object }
  if not ProfileArgumentsObject then Exit(False);
  F := FS;
  while (F <> nil) and F.IsArrow do F := F.Parent;
  if (F <> nil) and F.IsEvalOuter then Exit(ResolveUpval(FS, '%arguments') >= 0);
  Result := (F <> nil) and ((F.Parent <> nil) or (Goal = 0));
end;

procedure TCompiler.CompileDeleteIdent(const N: UnicodeString; Dest: Integer);
var C, I, T, J, R: Integer; Ends: TJumpList;
begin
  SetLength(Ends, 0);
  if WithCount > 0 then
  begin
    C := WithsFor(N, WithIdxScratch);
    for I := 0 to C - 1 do
    begin
      T := AllocRegs(2);
      LoadIdentInternal(WithNames[WithIdxScratch[I]], T);
      if WithKinds[WithIdxScratch[I]] = 5 then
      begin
        { a namespace's export: tsc's delete N.x, whether or not the property is there }
        Emit(Ins(opDelProp, Dest, T, AtomConst(N)));
        SetLength(Ends, Length(Ends) + 1);
        Ends[High(Ends)] := EmitJ(opJmp, 0, 0);
        FreeTo(T);
        Break;
      end;
      Emit(Ins(opWithHas, T + 1, T, AtomConst(N)));
      J := EmitJ(opJF, T + 1, 0);
      Emit(Ins(opDelProp, Dest, T, AtomConst(N)));
      SetLength(Ends, Length(Ends) + 1);
      Ends[High(Ends)] := EmitJ(opJmp, 0, 0);
      PatchHere(J);
      FreeTo(T);
    end;
  end;
  if ResolveLocal(FS, N, R) or (ResolveUpval(FS, N) >= 0) or (ModImportsVisible and (ModImportSlot(N) >= 0)) or
     ((N = 'arguments') and ArgumentsBound) then
    Emit(Ins(opLoadFalse, Dest, 0, 0))
  else
    Emit(Ins(opDelGlobal, Dest, 0, AtomConst(N)));
  for I := 0 to High(Ends) do PatchHere(Ends[I]);
end;

procedure TCompiler.EmitSuperSet(const Key: UnicodeString; KeyExpr, Value: TGocciaExpression; Dest: Integer;
  SuperNode: TGocciaASTNode);
var H, Save, K, B, KeyOp, V: Integer;
begin
  Save := FS.FreeReg;
  { 13.3.7.1 the reference first: this, the key's value, then MakeSuperPropertyReference's GetSuperBase; the
    value after it, then PutValue (whose ToPropertyKey of the key opSetSuperB does) }
  B := AllocRegs(2);
  LoadThis(B + 1);
  if Assigned(KeyExpr) then
  begin
    K := AllocReg;
    ExprTo(KeyExpr, K);
    KeyOp := -1 - K;
  end
  else KeyOp := SuperIC(Key);
  H := HomeRegister(SuperNode);
  if H < 0 then
  begin
    H := AllocReg;
    LoadIdentInternal('%home', H);
  end;
  Emit(Ins(opSuperBase, B, H, 0));
  V := AllocReg;
  ExprTo(Value, V);
  Emit(Ins(opSetSuperB, V, B, KeyOp));
  if Dest <> V then Emit(Ins(opMov, Dest, V, 0));
  FreeTo(Save);
end;

{ a chain node starts: IsLink (the result) when it continues an enclosing node's chain, else it is the outermost
  and gets a fresh jump list (the enclosing one saved) }
function TCompiler.ChainBegin(var Saved: TJumpList): Boolean;
begin
  Result := ChainLink;
  ChainLink := False;
  if not Result then
  begin
    Saved := ChainJumps;
    SetLength(ChainJumps, 0);
  end;
end;

{ the end of a chain that short-circuits: they land here, where the caller loads what they give, and the whole
  chain's value jumps over that. The result is that jump, for the caller to patch; -1 when nothing short-circuits }
function TCompiler.ChainLand: Integer;
var I: Integer;
begin
  if Length(ChainJumps) = 0 then Exit(-1);
  Result := EmitJ(opJmp, 0, 0);
  for I := 0 to High(ChainJumps) do PatchHere(ChainJumps[I]);
end;

{ the outermost node of a chain: its short-circuits land here and give Dest undefined }
procedure TCompiler.ChainEnd(IsLink: Boolean; var Saved: TJumpList; Dest: Integer);
var J: Integer;
begin
  if IsLink then Exit;
  J := ChainLand;
  if J >= 0 then
  begin
    Emit(Ins(opLoadUndef, Dest, 0, 0));
    PatchHere(J);
  end;
  ChainJumps := Saved;
end;

{ the object or callee E of a chain node is a link of its chain when it is a member, call or private member
  expression (a parenthesized chain is a sequence: it ends its own chain) }
procedure TCompiler.ChainObject(E: TGocciaExpression);
begin
  ChainLink := (E is TGocciaMemberExpression) or (E is TGocciaCallExpression) or (E is TGocciaPrivateMemberExpression);
end;

procedure TCompiler.ChainAdd(J: Integer);
begin
  SetLength(ChainJumps, Length(ChainJumps) + 1);
  ChainJumps[High(ChainJumps)] := J;
end;

{ F.arguments (the legacy function reflection) is the arguments object of F's newest active call, with every
  argument passed. A call keeps only its declared parameters unless the function has an arguments object, so a
  read of N.arguments or X.N.arguments gives the enclosing non-strict function named N one }
procedure TCompiler.NoteLegacyArgumentsRead(O: TGocciaExpression);
var N: UnicodeString; F: TFuncState;
begin
  if O is TGocciaIdentifierExpression then N := TGocciaIdentifierExpression(O).Name
  else if (O is TGocciaMemberExpression) and not TGocciaMemberExpression(O).Computed then
    N := TGocciaMemberExpression(O).PropertyName
  else Exit;
  if N = '' then Exit;
  F := FS;
  while F <> nil do
  begin
    if not F.IsArrow and (F.ArgsReg >= 0) and not F.Tpl^.IsStrict and (F.Tpl^.Name = KeptAtom(N)) then
    begin
      F.ArgsUsed := True;
      F.ArgsEscaped := True;
      Exit;
    end;
    F := F.Parent;
  end;
end;

procedure TCompiler.CompileMember(E: TGocciaMemberExpression; Dest: Integer);
var Save, O, K, Mark: Integer; IsLink, ArgLen, WasEscaped: Boolean; SavedJ: TJumpList;
begin
  if E.ObjectExpr is TGocciaSuperExpression then
  begin
    ChainLink := False;
    if E.Computed then CompileSuperMember('', E.PropertyExpression, Dest, E.ObjectExpr)
    else CompileSuperMember(E.PropertyName, nil, Dest, E.ObjectExpr);
    Exit;
  end;
  if not E.Computed and (E.PropertyName = 'arguments') then NoteLegacyArgumentsRead(E.ObjectExpr);
  IsLink := ChainBegin(SavedJ);
  Save := FS.FreeReg;
  ChainObject(E.ObjectExpr);
  { arguments.x and arguments[k] read the object only: no escape for its mapping (10.4.4) }
  SafeArgsUse := (E.ObjectExpr is TGocciaIdentifierExpression) and
    (TGocciaIdentifierExpression(E.ObjectExpr).Name = 'arguments');
  { arguments.length in a strict function nothing else has made use its arguments object yet: the count the call
    passed, which the object's length holds until a script changes it, and only a use of the object can. A non-strict
    function's arguments are also read from outside it, through f.arguments (Goccia.ObjModel LegacyCallerRead), which
    needs the object, so it keeps it. A generator's or an async function's frame resumes without its count, so theirs
    read the object }
  ArgLen := SafeArgsUse and not E.Computed and not E.Optional and (E.PropertyName = 'length') and not FS.IsArrow and
    FS.Tpl^.IsStrict and (FS.ArgsReg >= 0) and not FS.ArgsUsed and not FS.Tpl^.IsGenerator and not FS.Tpl^.IsAsync;
  Mark := FS.Tpl^.CodeLen;
  WasEscaped := FS.ArgsEscaped;
  O := ExprAny(E.ObjectExpr);
  SafeArgsUse := False;
  { the read was the function's own object's, one move from its register (LoadIdentStatic), not a with object's
    property, an upvalue or a binding named arguments: the move goes, and opArgCount answers. A later use of the
    object makes the function create it, and the end of the function then turns this back into its length's read }
  if ArgLen and (FS.Tpl^.CodeLen = Mark + 1) and (FS.Tpl^.Code[Mark] = Ins(opMov, O, FS.ArgsReg, 0)) then
  begin
    FS.Tpl^.CodeLen := Mark;
    FS.ArgsUsed := False;
    FS.ArgsEscaped := WasEscaped;
    ChainLink := False;
    NoteMemberPosition(E);
    K := NewIC('length');
    SetLength(FS.ArgLenSites, Length(FS.ArgLenSites) + 1);
    SetLength(FS.ArgLenICs, Length(FS.ArgLenICs) + 1);
    FS.ArgLenSites[High(FS.ArgLenSites)] := Emit(Ins(opArgCount, Dest, 0, 0));
    FS.ArgLenICs[High(FS.ArgLenICs)] := K;
    ChainEnd(IsLink, SavedJ, Dest);
    FreeTo(Save);
    Exit;
  end;
  ChainLink := False;
  if E.Optional then ChainAdd(EmitJ(opJNullish, O, 0));
  if E.Computed then
  begin
    { 13.3.2.1: the object is read before the key evaluates; a variable's register the key may change is copied }
    if (O < Save) and OperandMayChange(O, E.PropertyExpression) then
    begin
      K := AllocReg;
      Emit(Ins(opMov, K, O, 0));
      O := K;
    end;
    K := ExprAny(E.PropertyExpression);
    NoteMemberPosition(E);
    Emit(Ins(opGetElem, Dest, O, K));
  end
  else
  begin
  NoteMemberPosition(E);
  if E.PropertyName = 'length' then
    Emit(Ins(opGetLength, Dest, O, NewIC('length')))
  else
    Emit(Ins(opGetProp, Dest, O, NewIC(E.PropertyName)));
  end;
  ChainEnd(IsLink, SavedJ, Dest);
  FreeTo(Save);
end;

procedure TCompiler.CompileObject(E: TGocciaObjectExpression; Dest: Integer);
var Obj, V, K, I, Save, N, ProtoCount: Integer; P: TGocciaPropertySourceOrder; T: PFuncTemplate; NoParams: TGocciaParameterArray; ProtoSetter: Boolean;
  Pair: TPair<TGocciaExpression, TGocciaExpression>;
begin
  Save := FS.FreeReg;
  Obj := AllocReg;
  N := Length(E.PropertySourceOrder);
  if N > 60 then N := 60;
  Emit(Ins(opNewObj, Obj, 0, N));
  V := AllocReg;
  K := AllocReg;
  SetLength(NoParams, 0);
  { 13.2.5.1 early errors of an object literal that is not an assignment pattern: a CoverInitializedName
    (a shorthand property with an initializer) and a second __proto__: v }
  ProtoCount := 0;
  for I := 0 to High(E.PropertySourceOrder) do
  begin
    P := E.PropertySourceOrder[I];
    if P.PropertyType <> pstStatic then Continue;
    if not P.UsesColonSyntax and (P.Expression is TGocciaAssignmentExpression) then
      RaisePartEarlyError('Invalid shorthand property initializer', E.Span.Coordinates,
        P.Key, P.StartOffset, P.EndOffset, P.Expression);
    if (P.StaticKey = '__proto__') and P.UsesColonSyntax and not (P.Expression is TGocciaObjectMethodDefinition) then
    begin
      Inc(ProtoCount);
      if ProtoCount > 1 then
        RaisePartEarlyError('Duplicate __proto__ fields are not allowed in object literals', E.Span.Coordinates,
          P.Key, P.StartOffset, P.EndOffset, P.Expression);
    end;
  end;
  for I := 0 to High(E.PropertySourceOrder) do
  begin
    P := E.PropertySourceOrder[I];
    case P.PropertyType of
      pstStatic:
        begin
          { 13.2.5.6: __proto__: v (not a shorthand, not a method) sets the prototype and names nothing }
          ProtoSetter := (P.StaticKey = '__proto__') and P.UsesColonSyntax;
          if ProtoSetter then
            ExprTo(P.Expression, V)
          else if (P.Expression is TGocciaFunctionExpression) or (P.Expression is TGocciaArrowFunctionExpression) or
             (P.Expression is TGocciaObjectMethodDefinition) then
          begin
            CompileFuncExpr(P.Expression, V, P.StaticKey);
            { 15.4.4 DefineMethod: a method's [[HomeObject]] is the object (super reads through it) }
            if (P.Expression is TGocciaObjectMethodDefinition) and LastChildUsesHome then Emit(Ins(opSetHome, V, Obj, 0));
          end
          else if (P.Expression is TGocciaClassExpression) and (TGocciaClassExpression(P.Expression).ClassDefinition.Name = '') then
            CompileClass(TGocciaClassExpression(P.Expression).ClassDefinition, P.Expression, V, P.StaticKey)
          else
            ExprTo(P.Expression, V);
          if ProtoSetter then Emit(Ins(opSetProtoLit, Obj, V, 0))
          else Emit(Ins(opDefProp, Obj, V, AtomConst(P.StaticKey)));
        end;
      pstComputed:
        begin
          Pair := E.ComputedPropertiesInOrder[P.ComputedIndex];
          if Pair.Key is TGocciaSpreadExpression then
          begin
            ExprTo(TGocciaSpreadExpression(Pair.Key).Argument, V);
            Emit(Ins(opObjSpread, Obj, V, 0));
          end
          else
          begin
            ExprTo(Pair.Key, K);
            Emit(Ins(opToPropKey, K, K, 0));
            { 13.2.5.6: an anonymous function definition takes the key as its name }
            if Pair.Value is TGocciaObjectMethodDefinition then
            begin
              ExprTo(Pair.Value, V);
              if LastChildUsesHome then Emit(Ins(opSetHome, V, Obj, 0));
              Emit(Ins(opSetFnName, V, K, 0));
            end
            else CompileKeyedValue(Pair.Value, V, K);
            Emit(Ins(opDefPropC, Obj, K, V));
          end;
        end;
      pstGetter:
        begin
          ObjLiteralMethod := True;
          { an accessor's own "use strict" directive (10.2.1.1: its code is strict mode code) }
          if HasUseStrictDirective(TGocciaGetterExpression(P.Accessor).Body) then PendingStrict := 1;
          NextSloppyEval := deuSloppyDirectEval in TGocciaGetterExpression(P.Accessor).DirectEvalUsage;
          if CompileCoverage then CovFunctionNote(P.Accessor.Span, P.StartOffset, '');
          T := Returning(TGocciaGetterExpression(P.Accessor).ReturnType).CompileFunction('get ' + P.StaticKey, NoParams, TGocciaGetterExpression(P.Accessor).Body,
            False, True, False, False, False, False);
          T^.SourceRange := TGocciaGetterExpression(P.Accessor).SourceRange;
          EmitClosure(V, T);
          Emit(Ins(opDefGetter, Obj, V, CheckedAtomConst(P.StaticKey, MAX_C_SIGNED_INDEX) or DEF_ACCESSOR_ENUM));
        end;
      pstSetter:
        begin
          ObjLiteralMethod := True;
          if HasUseStrictDirective(TGocciaSetterExpression(P.Accessor).Body) then PendingStrict := 1;
          NextSloppyEval := deuSloppyDirectEval in TGocciaSetterExpression(P.Accessor).DirectEvalUsage;
          if CompileCoverage then CovFunctionNote(P.Accessor.Span, P.StartOffset, '');
          T := CompileFunction('set ' + P.StaticKey, TGocciaSetterExpression(P.Accessor).Parameters,
            TGocciaSetterExpression(P.Accessor).Body, False, True, False, False, False, False);
          T^.SourceRange := TGocciaSetterExpression(P.Accessor).SourceRange;
          EmitClosure(V, T);
          Emit(Ins(opDefSetter, Obj, V, CheckedAtomConst(P.StaticKey, MAX_C_SIGNED_INDEX) or DEF_ACCESSOR_ENUM));
        end;
      pstComputedGetter, pstComputedSetter:
        begin
          Pair := E.ComputedPropertiesInOrder[P.ComputedIndex];
          ExprTo(Pair.Key, K);
          if P.PropertyType = pstComputedGetter then
          begin
            ObjLiteralMethod := True;
            if HasUseStrictDirective(TGocciaGetterExpression(Pair.Value).Body) then PendingStrict := 1;
            NextSloppyEval := deuSloppyDirectEval in TGocciaGetterExpression(Pair.Value).DirectEvalUsage;
            if CompileCoverage then CovFunctionNote(Pair.Value.Span, P.StartOffset, '');
            T := Returning(TGocciaGetterExpression(Pair.Value).ReturnType).CompileFunction('get', NoParams, TGocciaGetterExpression(Pair.Value).Body,
              False, True, False, False, False, False);
            T^.SourceRange := TGocciaGetterExpression(Pair.Value).SourceRange;
            EmitClosure(V, T);
            Emit(Ins(opSetFnName, V, K, 1));
            Emit(Ins(opDefGetterC, Obj, V, K or DEF_ACCESSORC_ENUM));
          end
          else
          begin
            ObjLiteralMethod := True;
            if HasUseStrictDirective(TGocciaSetterExpression(Pair.Value).Body) then PendingStrict := 1;
            NextSloppyEval := deuSloppyDirectEval in TGocciaSetterExpression(Pair.Value).DirectEvalUsage;
            if CompileCoverage then CovFunctionNote(Pair.Value.Span, P.StartOffset, '');
            T := CompileFunction('set', TGocciaSetterExpression(Pair.Value).Parameters,
              TGocciaSetterExpression(Pair.Value).Body, False, True, False, False, False, False);
            T^.SourceRange := TGocciaSetterExpression(Pair.Value).SourceRange;
            EmitClosure(V, T);
            Emit(Ins(opSetFnName, V, K, 2));
            Emit(Ins(opDefSetterC, Obj, V, K or DEF_ACCESSORC_ENUM));
          end;
        end;
    else
      raise ECompileError.Create('unsupported object literal member');
    end;
  end;
  if Dest <> Obj then Emit(Ins(opMov, Dest, Obj, 0));
  FreeTo(Save);
end;

procedure TCompiler.CompileArray(E: TGocciaArrayExpression; Dest: Integer);
var Arr, V, I, Save: Integer; Simple: Boolean; C: TClass;
begin
  Save := FS.FreeReg;
  { (the element kinds by exact class: neither class has subclasses, and a literal's elements are many - an is
    check walks the class chain each time) }
  Simple := E.Elements.Count <= 64;
  if Simple then
    for I := 0 to E.Elements.Count - 1 do
    begin
      C := E.Elements[I].ClassType;
      if (C = TGocciaSpreadExpression) or (C = TGocciaHoleExpression) then Simple := False;
    end;
  if Simple and (E.Elements.Count > 0) then
  begin
    Arr := AllocReg;
    for I := 0 to E.Elements.Count - 1 do
    begin
      V := AllocReg;
      ExprTo(E.Elements[I], V);
    end;
    Emit(Ins(opNewArr, Arr, E.Elements.Count, Arr + 1));
    if Dest <> Arr then Emit(Ins(opMov, Dest, Arr, 0));
    FreeTo(Save);
    Exit;
  end;
  Arr := AllocReg;
  Emit(Ins(opNewArr, Arr, 0, 0));
  V := AllocReg;
  for I := 0 to E.Elements.Count - 1 do
  begin
    C := E.Elements[I].ClassType;
    if C = TGocciaSpreadExpression then
    begin
      ExprTo(TGocciaSpreadExpression(E.Elements[I]).Argument, V);
      Emit(Ins(opArrSpread, Arr, V, 0));
    end
    else if C = TGocciaHoleExpression then
      Emit(Ins(opArrHole, Arr, 0, 0))
    else
    begin
      ExprTo(E.Elements[I], V);
      Emit(Ins(opArrPush, Arr, V, 0));
    end;
  end;
  if Dest <> Arr then Emit(Ins(opMov, Dest, Arr, 0));
  FreeTo(Save);
end;

procedure TCompiler.CompileTemplate(E: TGocciaTemplateWithInterpolationExpression; Dest: Integer);
var Save, T, R, I: Integer; Part: TGocciaExpression; IsText: Boolean;
begin
  Save := FS.FreeReg;
  if IsVarReg(Dest) then
  begin
    T := AllocReg;
    CompileTemplate(E, T);
    Emit(Ins(opMov, Dest, T, 0));
    FreeTo(Save);
    Exit;
  end;
  T := AllocReg;
  R := Dest;
  for I := 0 to E.Parts.Count - 1 do
  begin
    { text needs no ToString, and none at all adds nothing }
    Part := E.Parts[I];
    IsText := (Part is TGocciaLiteralExpression) and (TGocciaLiteralExpression(Part).Kind = lkString);
    if IsText and (TGocciaLiteralExpression(Part).StringValue = '') then Continue;
    { the first part starts the result, each other is appended to it }
    ExprTo(Part, R);
    if not IsText then Emit(Ins(opToStr, R, R, 0));
    if R = T then Emit(Ins(opAdd, Dest, Dest, T));
    R := T;
  end;
  if R = Dest then LoadString('', Dest);
  FreeTo(Save);
end;

// a tagged template calls the tag with (strings, ...values); strings has a raw property
procedure TCompiler.CompileTagged(E: TGocciaTaggedTemplateExpression; Dest: Integer);
var Base, I, Strs, Raw, V: Integer; K, Site, JMade: Integer;
begin
  { the tag's call passes the strings and one argument per substitution }
  if E.Expressions.Count > 65534 then
    RaiseLimitError('Too many substitutions in one tagged template: more than 65534', E);
  Base := FS.FreeReg;
  AllocRegs(2);
  { no chain scope of its own: a tag holds no optional link outside parentheses (13.3.1.1, the parser refuses it), so
    it adds no jump to a chain around the template }
  if CompileMethodRef(E.Tag, Base) then
    { obj.tag`...`, obj.#tag`...`, super.tag`...`: the value and its this are loaded }
  else if (E.Tag is TGocciaIdentifierExpression) and (WithCount > 0) then
    { a name a with object holds: that object is this (as for a call, 13.3.6.1 EvaluateCall's reference) }
    LoadIdentThis(TGocciaIdentifierExpression(E.Tag).Name, Base, Base + 1, True, E.Tag)
  else
  begin
    ExprTo(E.Tag, Base);
    Emit(Ins(opLoadUndef, Base + 1, 0, 0));
  end;
  Strs := AllocReg;
  { 13.2.8.4 GetTemplateObject: one frozen template object per site and realm }
  { the site numbers are the thread's (a bytecode file reserves its own the same way), so the limit counts every tagged
    template this thread compiled }
  Site := ReserveTemplateSites(1);
  if Site < 0 then
    raise ECompileError.Create('Too many tagged templates compiled on one thread: more than 8388607');
  Emit(Ins(opTemplateObj, Strs, 0, Site));
  JMade := EmitJ(opJNotUndef, Strs, 0);
  Emit(Ins(opNewArr, Strs, 0, 0));
  V := AllocReg;
  for I := 0 to High(E.CookedStrings) do
  begin
    if (I <= High(E.CookedValid)) and not E.CookedValid[I] then Emit(Ins(opLoadUndef, V, 0, 0))
    else LoadString(E.CookedStrings[I], V);
    Emit(Ins(opArrPush, Strs, V, 0));
  end;
  Raw := V;
  Emit(Ins(opNewArr, Raw, 0, 0));
  K := AllocReg;
  for I := 0 to High(E.RawStrings) do
  begin
    LoadString(E.RawStrings[I], K);
    Emit(Ins(opArrPush, Raw, K, 0));
  end;
  Emit(Ins(opDefMethod, Strs, Raw, AtomConst('raw')));
  FreeTo(Strs + 1);
  Emit(Ins(opTemplateObj, Strs, 1, Site));
  PatchHere(JMade);
  for I := 0 to E.Expressions.Count - 1 do
  begin
    V := AllocReg;
    ExprTo(E.Expressions[I], V);
  end;
  NotePosition(E.Tag, False);
  RecordCallSite(E.Tag);
  Emit(Ins(opCall, Base, 1 + E.Expressions.Count, 0) or (QWord(Ord(IsTailCall(E))) shl 41));
  if Dest <> Base then Emit(Ins(opMov, Dest, Base, 0));
  FreeTo(Base);
end;

{ assignment target with the value in Src }
procedure TCompiler.AssignToTarget(T: TGocciaExpression; Src: Integer);
var Save, O, K: Integer; M: TGocciaMemberExpression;
begin
  Save := FS.FreeReg;
  if T is TGocciaIdentifierExpression then StoreIdent(TGocciaIdentifierExpression(T).Name, Src, False, T)
  else if (T is TGocciaMemberExpression) and (TGocciaMemberExpression(T).ObjectExpr is TGocciaSuperExpression) then
  begin
    M := TGocciaMemberExpression(T);
    if M.Computed then EvalSuperRef('', M.PropertyExpression, O, K, M.ObjectExpr) else EvalSuperRef(M.PropertyName, nil, O, K, M.ObjectExpr);
    Emit(Ins(opSetSuperB, Src, O, K));
  end
  else if T is TGocciaMemberExpression then
  begin
    M := TGocciaMemberExpression(T);
    O := ExprAny(M.ObjectExpr);
    if M.Computed then
    begin
      K := ExprAny(M.PropertyExpression);
      Emit(Ins(opSetElem, O, K, Src));
    end
    else
      Emit(Ins(opSetProp, O, Src, NewIC(M.PropertyName)));
  end
  else if T is TGocciaPrivateMemberExpression then
  begin
    O := ExprAny(TGocciaPrivateMemberExpression(T).ObjectExpr);
    K := AllocReg;
    LoadIdent(PrivKeyName(TGocciaPrivateMemberExpression(T).PrivateName), K, T);
    Emit(Ins(opSetPriv, O, Src, K));
  end
  else if T is TGocciaDestructuringPattern then
    BindPattern(TGocciaDestructuringPattern(T), Src, False, False)
  else
    raise ECompileError.Create('unsupported assignment target ' + T.ClassName);
  FreeTo(Save);
end;

procedure TCompiler.CompileAssign(E: TGocciaExpression; Dest: Integer);
var Save, O, K, V, R, J: Integer; A: TGocciaAssignmentExpression; PA: TGocciaPropertyAssignmentExpression;
  CA: TGocciaComputedPropertyAssignmentExpression; CO: TGocciaCompoundAssignmentExpression;
  PC: TGocciaPropertyCompoundAssignmentExpression; CC: TGocciaComputedPropertyCompoundAssignmentExpression;
  Op: TGocciaTokenType; IC: Integer; AName: UnicodeString; Discard: Boolean; BOp: TOp; Rf: TNameRef;
  { Name: the identifier a logical assignment assigns to, for the NamedEvaluation of an anonymous function or class
    (13.15.2: &&=, ||= and ??= only) }
  procedure Combine(Op: TGocciaTokenType; Cur, ValE: TGocciaExpression; CurReg, Dst: Integer; out ShortJ: Integer;
    const Name: UnicodeString = '');
  begin
    ShortJ := -1;
    case Op of
      gttLogicalAndAssign: begin ShortJ := EmitJ(opJF, CurReg, 0); CompileFieldValue(ValE, Dst, Name); end;
      gttLogicalOrAssign: begin ShortJ := EmitJ(opJT, CurReg, 0); CompileFieldValue(ValE, Dst, Name); end;
      gttNullishCoalescingAssign: begin ShortJ := EmitJ(opJNotNullish, CurReg, 0); CompileFieldValue(ValE, Dst, Name); end;
    else
      begin
        V := AllocReg;
        ExprTo(ValE, V);
        Emit(Ins(BinOpFor(Op), Dst, CurReg, V));
      end;
    end;
  end;
  { Dest is a variable's own register (y = o.p = v, let y = (y = 1)): E's store can throw or run code that reads the
    variable, which still has its old value or its hole then, so the value reaches Dest after the store }
  procedure ToVariableLast;
  begin
    V := AllocReg;
    CompileAssign(E, V);
    Emit(Ins(opMov, Dest, V, 0));
  end;
begin
  Save := FS.FreeReg;
  Discard := TopDiscard;
  TopDiscard := False;
  if E is TGocciaAssignmentExpression then
  begin
    A := TGocciaAssignmentExpression(E);
    { 13.15.2 step 1.c: NamedEvaluation only when the target IsIdentifierRef (a parenthesized one is not) }
    AName := A.Name;
    NoteWrite(A.Name);
    if Assigned(A.Target) and A.Target.Parenthesized then AName := '';
    if ResolveLocal(FS, A.Name, R) and not BindingIsConst(A.Name) and not InTDZ(A.Name) and (BindingType(A.Name) = 0) and not ParamInTDZ(A.Name, R) and
       ((WithCount = 0) or (WithsFor(A.Name, WithIdxScratch) = 0)) then
    begin
      if (A.Value is TGocciaFunctionExpression) or (A.Value is TGocciaArrowFunctionExpression) then CompileFuncExpr(A.Value, R, AName)
      else if (A.Value is TGocciaClassExpression) and (TGocciaClassExpression(A.Value).ClassDefinition.Name = '') then
        CompileClass(TGocciaClassExpression(A.Value).ClassDefinition, A.Value, R, AName)
      else ExprTo(A.Value, R);
      if (Dest <> R) and not Discard then Emit(Ins(opMov, Dest, R, 0));
    end
    else if IsVarReg(Dest) then ToVariableLast
    else if (WithsFor(A.Name, WithIdxScratch) > 0) or (not PureRead(A.Value) and IsGlobalRef(A.Name)) then
    begin
      { a namespace's export is tsc's N.x = ..., a property assignment that names no function }
      if (WithsFor(A.Name, WithIdxScratch) > 0) and (WithKinds[WithIdxScratch[0]] = 5) then AName := '';
      { 13.15.2 step 1.a: the reference is resolved before the value is evaluated }
      ResolveName(A.Name, AssignTargetNode(A), Rf);
      CompileFieldValue(A.Value, Dest, AName);
      StoreIdentRef(A.Name, Rf, Dest);
    end
    else
    begin
      CompileFieldValue(A.Value, Dest, AName);   { NamedEvaluation of an anonymous function or class }
      StoreIdent(A.Name, Dest, False, AssignTargetNode(A));
    end;
  end
  else if (E is TGocciaPropertyAssignmentExpression) and (TGocciaPropertyAssignmentExpression(E).ObjectExpr is TGocciaSuperExpression) then
  begin
    { 13.15.2 super.name = v: this first (MakeSuperPropertyReference), then the value; [[Set]] on the home object's
      prototype with this as the receiver }
    PA := TGocciaPropertyAssignmentExpression(E);
    EmitSuperSet(PA.PropertyName, nil, PA.Value, Dest, PA.ObjectExpr);
  end
  else if (E is TGocciaComputedPropertyAssignmentExpression) and (TGocciaComputedPropertyAssignmentExpression(E).ObjectExpr is TGocciaSuperExpression) then
  begin
    CA := TGocciaComputedPropertyAssignmentExpression(E);
    EmitSuperSet('', CA.PropertyExpression, CA.Value, Dest, CA.ObjectExpr);
  end
  else if IsVarReg(Dest) and ((E is TGocciaPropertyAssignmentExpression) or
          (E is TGocciaComputedPropertyAssignmentExpression) or (E is TGocciaPrivatePropertyAssignmentExpression)) then
    ToVariableLast
  else if E is TGocciaPropertyAssignmentExpression then
  begin
    { the base is read before the value: a local's own register only when the value cannot run code that
      reassigns it }
    PA := TGocciaPropertyAssignmentExpression(E);
    if PureRead(PA.Value) or OwnBase(PA.ObjectExpr, nil, PA.Value) then O := ExprAny(PA.ObjectExpr)
    else begin O := AllocReg; ExprTo(PA.ObjectExpr, O); end;
    if O = Dest then begin O := AllocReg; Emit(Ins(opMov, O, Dest, 0)); end;
    if Discard and PureRead(PA.Value) then V := ExprAny(PA.Value)
    else begin ExprTo(PA.Value, Dest); V := Dest; end;
    Emit(Ins(opSetProp, O, V, NewIC(PA.PropertyName)));
  end
  else if E is TGocciaComputedPropertyAssignmentExpression then
  begin
    { 13.15.2: base, then key, then value; locals' own registers where nothing evaluated later can reassign them }
    CA := TGocciaComputedPropertyAssignmentExpression(E);
    if (PureRead(CA.Value) and PureRead(CA.PropertyExpression)) or
       OwnBase(CA.ObjectExpr, CA.PropertyExpression, CA.Value) then
      O := ExprAny(CA.ObjectExpr)
    else begin O := AllocReg; ExprTo(CA.ObjectExpr, O); end;
    if PureRead(CA.Value) or StableBase(CA.PropertyExpression) then K := ExprAny(CA.PropertyExpression)
    else begin K := AllocReg; ExprTo(CA.PropertyExpression, K); end;
    if (O = Dest) or (K = Dest) then
    begin
      R := AllocReg;
      ExprTo(CA.Value, R);
      Emit(Ins(opSetElem, O, K, R));
      if not Discard then Emit(Ins(opMov, Dest, R, 0));
    end
    else
    begin
      if Discard and PureRead(CA.Value) then V := ExprAny(CA.Value)
      else begin ExprTo(CA.Value, Dest); V := Dest; end;
      Emit(Ins(opSetElem, O, K, V));
    end;
  end
  else if (E is TGocciaCompoundAssignmentExpression) and NoteWriteB(TGocciaCompoundAssignmentExpression(E).Name) and
          not (TGocciaCompoundAssignmentExpression(E).Operator in [gttLogicalAndAssign, gttLogicalOrAssign, gttNullishCoalescingAssign]) and
          PureRead(TGocciaCompoundAssignmentExpression(E).Value) and
          ResolveLocal(FS, TGocciaCompoundAssignmentExpression(E).Name, R) and
          not BindingIsConst(TGocciaCompoundAssignmentExpression(E).Name) and
          not InTDZ(TGocciaCompoundAssignmentExpression(E).Name) and (BindingType(TGocciaCompoundAssignmentExpression(E).Name) = 0) and not ParamInTDZ(TGocciaCompoundAssignmentExpression(E).Name, R) and
          ((WithCount = 0) or (WithsFor(TGocciaCompoundAssignmentExpression(E).Name, WithIdxScratch) = 0)) then
  begin
    { x op= v on a local, v a literal or a local: in place (nothing between the read of x and the operation can
      change it); x += k and x -= k for a small integer k as one immediate add }
    CO := TGocciaCompoundAssignmentExpression(E);
    BOp := BinOpFor(CO.Operator);
    if (BOp in [opAdd, opSub]) and (CO.Value is TGocciaLiteralExpression) and
       (TGocciaLiteralExpression(CO.Value).Kind = lkNumber) and
       IsInt(MkNumber(TGocciaLiteralExpression(CO.Value).NumberValue)) and
       (Abs(IntOf(MkNumber(TGocciaLiteralExpression(CO.Value).NumberValue))) < 4000000) and
       ((BOp = opAdd) or (IntOf(MkNumber(TGocciaLiteralExpression(CO.Value).NumberValue)) <> 0)) then
    begin
      K := IntOf(MkNumber(TGocciaLiteralExpression(CO.Value).NumberValue));
      if BOp = opAdd then Emit(Ins(opAddI, R, R, K)) else Emit(Ins(opSubI, R, R, -K));
    end
    else
    begin
      V := ExprAny(CO.Value);
      Emit(Ins(BOp, R, R, V));
    end;
    if (Dest <> R) and not Discard then Emit(Ins(opMov, Dest, R, 0));
  end
  else if E is TGocciaCompoundAssignmentExpression then
  begin
    CO := TGocciaCompoundAssignmentExpression(E);
    { 13.15.2: NamedEvaluation only when the target IsIdentifierRef (a parenthesized one is not) }
    if CO.InferName and not (Assigned(CO.Target) and CO.Target.Parenthesized) then AName := CO.Name else AName := '';
    R := AllocReg;
    if WithsFor(CO.Name, WithIdxScratch) > 0 then
    begin
      K := AllocReg;
      LoadIdentThis(CO.Name, R, K, False, AssignTargetNode(CO));
      Combine(CO.Operator, nil, CO.Value, R, R, J, AName);
      StoreIdentRef(CO.Name, WithRef(K), R, True);
    end
    else if not (CO.Operator in [gttLogicalAndAssign, gttLogicalOrAssign, gttNullishCoalescingAssign]) and
       ResolveLocal(FS, CO.Name, K) and not BindingIsConst(CO.Name) and not InTDZ(CO.Name) and (BindingType(CO.Name) = 0) and not ParamInTDZ(CO.Name, K) then
    begin
      { a local: its value read first (the operand may change it), the result written to its register directly }
      LoadIdent(CO.Name, R, AssignTargetNode(CO));
      NoteWrite(CO.Name);
      Combine(CO.Operator, nil, CO.Value, R, K, J, AName);
      if (Dest <> K) and not Discard then Emit(Ins(opMov, Dest, K, 0));
      FreeTo(Save);
      Exit;
    end
    else
    begin
      LoadIdent(CO.Name, R, AssignTargetNode(CO));
      Combine(CO.Operator, nil, CO.Value, R, R, J, AName);
      StoreIdent(CO.Name, R, False, AssignTargetNode(CO), True);
    end;
    if J >= 0 then PatchHere(J);
    if not Discard then Emit(Ins(opMov, Dest, R, 0));
  end
  else if (E is TGocciaPropertyCompoundAssignmentExpression) and
          (TGocciaPropertyCompoundAssignmentExpression(E).ObjectExpr is TGocciaSuperExpression) then
  begin
    PC := TGocciaPropertyCompoundAssignmentExpression(E);
    EvalSuperRef(PC.PropertyName, nil, O, K, PC.ObjectExpr);
    R := AllocReg;
    Emit(Ins(opGetSuperB, R, O, K));
    Combine(PC.Operator, nil, PC.Value, R, R, J);
    Emit(Ins(opSetSuperB, R, O, K));
    if J >= 0 then PatchHere(J);
    Emit(Ins(opMov, Dest, R, 0));
  end
  else if (E is TGocciaComputedPropertyCompoundAssignmentExpression) and
          (TGocciaComputedPropertyCompoundAssignmentExpression(E).ObjectExpr is TGocciaSuperExpression) then
  begin
    CC := TGocciaComputedPropertyCompoundAssignmentExpression(E);
    EvalSuperRef('', CC.PropertyExpression, O, K, CC.ObjectExpr);
    R := AllocReg;
    Emit(Ins(opGetSuperB, R, O, K));   { converts the key in place: PutValue does not repeat ToPropertyKey }
    Combine(CC.Operator, nil, CC.Value, R, R, J);
    Emit(Ins(opSetSuperB, R, O, K));
    if J >= 0 then PatchHere(J);
    Emit(Ins(opMov, Dest, R, 0));
  end
  else if E is TGocciaPropertyCompoundAssignmentExpression then
  begin
    PC := TGocciaPropertyCompoundAssignmentExpression(E);
    O := AllocReg; ExprTo(PC.ObjectExpr, O);
    R := AllocReg;
    IC := NewIC(PC.PropertyName);
    Emit(Ins(opGetProp, R, O, IC));
    Combine(PC.Operator, nil, PC.Value, R, R, J);
    Emit(Ins(opSetProp, O, R, NewIC(PC.PropertyName)));
    if J >= 0 then PatchHere(J);
    Emit(Ins(opMov, Dest, R, 0));
  end
  else if E is TGocciaComputedPropertyCompoundAssignmentExpression then
  begin
    CC := TGocciaComputedPropertyCompoundAssignmentExpression(E);
    O := AllocReg; ExprTo(CC.ObjectExpr, O);
    K := AllocReg; ExprTo(CC.PropertyExpression, K);
    Emit(Ins(opToPropKey, K, K, O + 1));   { C: the base, ToObject'd first (GetValue) }
    R := AllocReg;
    Emit(Ins(opGetElem, R, O, K));
    Combine(CC.Operator, nil, CC.Value, R, R, J);
    Emit(Ins(opSetElem, O, K, R));
    if J >= 0 then PatchHere(J);
    Emit(Ins(opMov, Dest, R, 0));
  end
  else if E is TGocciaPrivatePropertyAssignmentExpression then
  begin
    O := AllocReg; ExprTo(TGocciaPrivatePropertyAssignmentExpression(E).ObjectExpr, O);
    K := AllocReg; LoadIdent(PrivKeyName(TGocciaPrivatePropertyAssignmentExpression(E).PrivateName), K,
      AssignTargetNode(TGocciaTargetedAssignmentExpression(E)));
    CompileFieldValue(TGocciaPrivatePropertyAssignmentExpression(E).Value, Dest, '');
    Emit(Ins(opSetPriv, O, Dest, K));
  end
  else if E is TGocciaPrivatePropertyCompoundAssignmentExpression then
  begin
    O := AllocReg; ExprTo(TGocciaPrivatePropertyCompoundAssignmentExpression(E).ObjectExpr, O);
    K := AllocReg; LoadIdent(PrivKeyName(TGocciaPrivatePropertyCompoundAssignmentExpression(E).PrivateName), K,
      AssignTargetNode(TGocciaTargetedAssignmentExpression(E)));
    R := AllocReg;
    Emit(Ins(opGetPriv, R, O, K));
    Combine(TGocciaPrivatePropertyCompoundAssignmentExpression(E).Operator, nil,
      TGocciaPrivatePropertyCompoundAssignmentExpression(E).Value, R, R, J);
    Emit(Ins(opSetPriv, O, R, K));
    if J >= 0 then PatchHere(J);
    Emit(Ins(opMov, Dest, R, 0));
  end
  else if E is TGocciaDestructuringAssignmentExpression then
  begin
    if (Dest < Length(FS.VarRegs)) and (FS.VarRegs[Dest] > 0) then
    begin
      { a binding's register as the destination (let y = [y] = []): the pattern's stores still see its hole, and
        the expression's value is the right side's, whatever the pattern assigns to the binding }
      R := AllocReg;
      ExprTo(TGocciaDestructuringAssignmentExpression(E).Right, R);
      V := AllocReg;
      Emit(Ins(opMov, V, R, 0));
      BindPattern(TGocciaDestructuringAssignmentExpression(E).Left, V, False, False);
      Emit(Ins(opMov, Dest, R, 0));
    end
    else
    begin
      ExprTo(TGocciaDestructuringAssignmentExpression(E).Right, Dest);
      R := AllocReg;
      Emit(Ins(opMov, R, Dest, 0));
      BindPattern(TGocciaDestructuringAssignmentExpression(E).Left, R, False, False);
    end;
  end;
  FreeTo(Save);
end;

procedure TCompiler.CompileIncrement(E: TGocciaIncrementExpression; Dest: Integer);
var Save, O, K, Cur, Nw: Integer; M: TGocciaMemberExpression; Delta: Integer; Name: UnicodeString; R: Integer;
  Discard: Boolean;
begin
  Save := FS.FreeReg;
  Discard := TopDiscard;
  TopDiscard := False;
  if E.Operator = gttIncrement then Delta := 1 else Delta := -1;
  if E.Operand is TGocciaIdentifierExpression then
  begin
    Name := TGocciaIdentifierExpression(E.Operand).Name;
    NoteWrite(Name);
    if ResolveLocal(FS, Name, R) and not BindingIsConst(Name) and not InTDZ(Name) and (BindingType(Name) = 0) and not ParamInTDZ(Name, R) and
       ((WithCount = 0) or (WithsFor(Name, WithIdxScratch) = 0)) then
    begin
      { an unused x++ is ++x: no copy of the old value }
      if E.IsPrefix or Discard then
      begin
        Emit(Ins(opIncI, R, R, Delta));
        if (Dest <> R) and not Discard then Emit(Ins(opMov, Dest, R, 0));
      end
      { x = x++: the old value is what x gets, and nothing reads x before it does (a store in between, as in
        x = o.p = x++, takes the value in a register of its own), so the new value is not made }
      else if Dest = R then Emit(Ins(opToNumeric, R, R, 0))
      else
      begin
        Emit(Ins(opToNumeric, Dest, R, 0));
        Emit(Ins(opIncI, R, Dest, Delta));
      end;
      FreeTo(Save);
      Exit;
    end;
    Cur := AllocReg; Nw := AllocReg;
    if WithsFor(Name, WithIdxScratch) > 0 then
    begin
      K := AllocReg;
      LoadIdentThis(Name, Cur, K, False, E.Operand);
      Emit(Ins(opToNumeric, Cur, Cur, 0));
      Emit(Ins(opIncI, Nw, Cur, Delta));
      StoreIdentRef(Name, WithRef(K), Nw, True);
    end
    else
    begin
      LoadIdent(Name, Cur, E.Operand);
      Emit(Ins(opToNumeric, Cur, Cur, 0));
      Emit(Ins(opIncI, Nw, Cur, Delta));
      StoreIdent(Name, Nw, False, E.Operand, True);
    end;
  end
  else if (E.Operand is TGocciaMemberExpression) and (TGocciaMemberExpression(E.Operand).ObjectExpr is TGocciaSuperExpression) then
  begin
    M := TGocciaMemberExpression(E.Operand);
    if M.Computed then EvalSuperRef('', M.PropertyExpression, O, K, M.ObjectExpr) else EvalSuperRef(M.PropertyName, nil, O, K, M.ObjectExpr);
    Cur := AllocReg; Nw := AllocReg;
    Emit(Ins(opGetSuperB, Cur, O, K));
    Emit(Ins(opToNumeric, Cur, Cur, 0));
    Emit(Ins(opIncI, Nw, Cur, Delta));
    Emit(Ins(opSetSuperB, Nw, O, K));
  end
  else if E.Operand is TGocciaMemberExpression then
  begin
    M := TGocciaMemberExpression(E.Operand);
    O := AllocReg; ExprTo(M.ObjectExpr, O);
    Cur := AllocReg; Nw := AllocReg;
    if M.Computed then
    begin
      K := AllocReg; ExprTo(M.PropertyExpression, K);
      Emit(Ins(opToPropKey, K, K, O + 1));
      Emit(Ins(opGetElem, Cur, O, K));
      Emit(Ins(opToNumeric, Cur, Cur, 0));
      Emit(Ins(opIncI, Nw, Cur, Delta));
      Emit(Ins(opSetElem, O, K, Nw));
    end
    else
    begin
      Emit(Ins(opGetProp, Cur, O, NewIC(M.PropertyName)));
      Emit(Ins(opToNumeric, Cur, Cur, 0));
      Emit(Ins(opIncI, Nw, Cur, Delta));
      Emit(Ins(opSetProp, O, Nw, NewIC(M.PropertyName)));
    end;
  end
  else if E.Operand is TGocciaPrivateMemberExpression then
  begin
    O := AllocReg; ExprTo(TGocciaPrivateMemberExpression(E.Operand).ObjectExpr, O);
    K := AllocReg; LoadIdent(PrivKeyName(TGocciaPrivateMemberExpression(E.Operand).PrivateName), K, E.Operand);
    Cur := AllocReg; Nw := AllocReg;
    Emit(Ins(opGetPriv, Cur, O, K));
    Emit(Ins(opToNumeric, Cur, Cur, 0));
    Emit(Ins(opIncI, Nw, Cur, Delta));
    Emit(Ins(opSetPriv, O, Nw, K));
  end
  else
    raise ECompileError.Create('unsupported increment target');
  if E.IsPrefix then Emit(Ins(opMov, Dest, Nw, 0)) else Emit(Ins(opMov, Dest, Cur, 0));
  FreeTo(Save);
end;

procedure TCompiler.CompileConditional(C: TGocciaConditionalExpression; Dest: Integer);
var J, Br, ThenPath, ElsePath: Integer; FalseL: TJumpList; Locs: TGocciaCoverageLocArray;
begin
  NoBareYield(C.Condition);
  SetLength(FalseL, 0);
  { Istanbul's cond-expr branch: the consequent and the alternate }
  Br := -1;
  ThenPath := 0;
  ElsePath := 1;
  if CompileCoverage and CovOnNode(C) then
  begin
    if CovPathIgnored(C.Consequent) then begin ThenPath := -1; ElsePath := 0; end;
    if CovPathIgnored(C.Alternate) then ElsePath := -1;
    SetLength(Locs, Ord(ThenPath >= 0) + Ord(ElsePath >= 0));
    if ThenPath >= 0 then Locs[ThenPath] := CovLocOf(C.Consequent);
    if ElsePath >= 0 then Locs[ElsePath] := CovLocOf(C.Alternate);
    Br := CovBranch('cond-expr', CovLocOf(C), Locs);
  end;
  BranchFalse(C.Condition, FalseL);
  CovPath(Br, ThenPath);
  ExprTo(C.Consequent, Dest);
  J := EmitJ(opJmp, 0, 0);
  PatchListHere(FalseL);
  CovPath(Br, ElsePath);
  ExprTo(C.Alternate, Dest);
  PatchHere(J);
end;

{ out of line: the message is a managed temporary, which would give the
  caller an implicit exception frame }
procedure TCompiler.RaiseUnsupported(const AWhat: UnicodeString; N: TObject);
begin
  raise ECompileError.Create('unsupported ' + AWhat + ' ' + N.ClassName);
end;


procedure TCompiler.ExprTo(E: TGocciaExpression; Dest: Integer);
var Save, R, J, J2, L: Integer; SE: TGocciaSequenceExpression;
  I: Integer; F: TFuncState; Here: Byte;
begin
  if E = nil then begin Emit(Ins(opLoadUndef, Dest, 0, 0)); Exit; end;
  if PtrUInt(@Here) < StackFloor then RaiseStackExhausted(E);
  Dec(LimitCountdown);
  if LimitCountdown <= 0 then CheckCompileLimits(LimitCountdown);
  if Prof <> nil then ProfExpr(E);
  NotePosition(E, False);
  L := FS.CurLine;
  case KindOf(ExprKinds, ExprClasses, E) of
    0: CompileLiteral(TGocciaLiteralExpression(E), Dest);
    1: LoadIdent(TGocciaIdentifierExpression(E).Name, Dest, E);
    2: LoadThis(Dest);
    3: CompileBinary(TGocciaBinaryExpression(E), Dest);
    4: CompileUnary(TGocciaUnaryExpression(E), Dest);
    5: CompileCall(TGocciaCallExpression(E), Dest);
    6: CompileNew(TGocciaNewExpression(E), Dest);
    7: CompileMember(TGocciaMemberExpression(E), Dest);
    8: CompileObject(TGocciaObjectExpression(E), Dest);
    9: CompileArray(TGocciaArrayExpression(E), Dest);
    10, 11, 12: CompileFuncExpr(E, Dest);
    13: CompileClass(TGocciaClassExpression(E).ClassDefinition, E, Dest);
    14, 15: CompileAssign(E, Dest);
    16: CompileIncrement(TGocciaIncrementExpression(E), Dest);
    17: LoadString(TGocciaTemplateLiteralExpression(E).Value, Dest);
    18: CompileTemplate(TGocciaTemplateWithInterpolationExpression(E), Dest);
    19: CompileTagged(TGocciaTaggedTemplateExpression(E), Dest);
    20: CompileConditional(TGocciaConditionalExpression(E), Dest);
  else
  if E is TGocciaSequenceExpression then
  begin
    SE := TGocciaSequenceExpression(E);
    for I := 0 to SE.Expressions.Count - 2 do ExprDiscard(SE.Expressions[I]);
    ExprTo(SE.Expressions[SE.Expressions.Count - 1], Dest);
  end
  else if E is TGocciaCallAssignmentTargetExpression then
  begin
    { B.3.9 Runtime Errors for Function Call Assignment Targets: the call runs, then a ReferenceError }
    Save := FS.FreeReg;
    ExprAny(TGocciaCallAssignmentTargetExpression(E).Call);
    FreeTo(Save);
    Emit(Ins(opThrowConst, 0, 3, AtomConst('Invalid assignment target')));
    { the value is never evaluated }
    if Checking then ExprAny(TGocciaCallAssignmentTargetExpression(E).Value);
    FreeTo(Save);
    Emit(Ins(opLoadUndef, Dest, 0, 0));
  end
  else if E is TGocciaNewTargetExpression then
  begin
    if NewTargetOutside then RaiseEvalAware('new.target expression is not allowed here', 'new.target', E);
    if InNamespaceBody then RaiseEarlyError(SErrorNamespaceNewTarget, E);
    if FS.IsArrow then
    begin
      { an arrow's new.target is its enclosing function's }
      F := FS;
      while (F.Parent <> nil) and F.IsArrow do F := F.Parent;
      if F.IsEvalOuter then
      begin
        { goal 4: eval code's new.target is its caller's }
        if ResolveUpval(FS, '%newtarget') >= 0 then LoadIdentInternal('%newtarget', Dest)
        else Emit(Ins(opLoadUndef, Dest, 0, 0));
      end
      else if F.IsArrow or (F.Parent = nil) or F.Tpl^.IsAsync or F.Tpl^.IsGenerator then
        Emit(Ins(opLoadUndef, Dest, 0, 0))
      else
      begin
        F.NewTargetUsed := True;
        LoadIdentInternal('%newtarget', Dest);
      end;
    end
    else
    begin
      if NewTargetOutside then RaiseEvalAware('new.target expression is not allowed here', 'new.target', E);
      R := NewTargetRegister;
      if R >= 0 then Emit(Ins(opMov, Dest, R, 0))
      else if NewTargetFromArrow then LoadIdentInternal('%newtarget', Dest)
      else Emit(Ins(opLoadUndef, Dest, 0, 0));
    end;
  end
  else if E is TGocciaPrivateMemberExpression then
    CompilePrivateGet(TGocciaPrivateMemberExpression(E), Dest)
  else if E is TGocciaRegexLiteralExpression then
  begin
    { a limit that the pattern meets is no error while Checking }
    CheckRegExpLiteral(TGocciaRegexLiteralExpression(E), not Checking);
    Emit(Ins(opRegExp, Dest, EncodeRegExpFlags(TGocciaRegexLiteralExpression(E).Flags),
      AtomConst(TGocciaRegexLiteralExpression(E).Pattern)));
  end
  else if E is TGocciaYieldExpression then
  begin
    { only a generator's own code yields: not its arrows, static blocks or field initializers }
    if not FS.Tpl^.IsGenerator or FS.Tpl^.IsArrow then RaiseEarlyError('Unexpected yield expression here', E);
    Save := FS.FreeReg;
    R := AllocReg;
    ExprTo(TGocciaYieldExpression(E).Operand, R);
    if TGocciaYieldExpression(E).IsDelegate and FS.Tpl^.IsAsync then
    begin
      { yield* in an async generator: R iterator, R+1 next, R+2 received value, R+3 mode, R+4 phase }
      AllocRegs(4);
      Emit(Ins(opGetAsyncIter, R, R, 0));
      Emit(Ins(opLoadUndef, R + 2, 0, 0));
      Emit(Ins(opLoadI, R + 3, 0, 0));
      Emit(Ins(opLoadI, R + 4, 0, 0));
      Emit(Ins(opYieldStarAsync, Dest, R, 0));
    end
    else if TGocciaYieldExpression(E).IsDelegate then
    begin
      { yield* (15.5.5): R iterator, R+1 next, R+2 received value, R+3 received mode }
      AllocRegs(3);
      Emit(Ins(opGetIter, R, R, 0));
      Emit(Ins(opLoadUndef, R + 2, 0, 0));
      Emit(Ins(opLoadI, R + 3, 0, 0));
      Emit(Ins(opYieldStar, Dest, R, 0));
    end
    else
    begin
      { 15.5.5: an async generator's yield awaits its operand first }
      if FS.Tpl^.IsAsync then Emit(Ins(opAwait, R, R, 0));
      ClearDeadAtSuspension(Dest, R);
      { live across the yield: what was allocated before its operand, and Dest. The operand's register is read
        before the frame suspends and not again, so the suspended frame does not keep what it yielded }
      Emit(Ins(opYield, Dest, R, Max(Save, Dest + 1)));
    end;
    FreeTo(Save);
  end
  else if E is TGocciaAwaitExpression then
  begin
    Save := FS.FreeReg;
    R := AllocReg;
    ExprTo(TGocciaAwaitExpression(E).Operand, R);
    ClearDeadAtSuspension(Dest, R);
    { as a yield's: the awaited value's register is not live across the suspension }
    Emit(Ins(opAwait, Dest, R, Max(Save, Dest + 1)));
    FreeTo(Save);
  end
  else
    if E is TGocciaImportCallExpression then
    begin
      Save := FS.FreeReg;
      R := AllocRegs(2);
      ExprTo(TGocciaImportCallExpression(E).Specifier, R);
      case TGocciaImportCallExpression(E).Phase of
        icpSource: L := 1;
        icpDefer: L := 2;
      else L := 0;
      end;
      { bit 4: the specifier is a string literal (the host's read policy exempts its module graph) }
      if (TGocciaImportCallExpression(E).Specifier is TGocciaLiteralExpression) and
         (TGocciaLiteralExpression(TGocciaImportCallExpression(E).Specifier).Kind = lkString) then
        L := L or 16;
      if Assigned(TGocciaImportCallExpression(E).Options) then
        ExprTo(TGocciaImportCallExpression(E).Options, R + 1);
      { the call, located at import (a failed import is reported there) }
      NotePosition(E, False);
      if Assigned(TGocciaImportCallExpression(E).Options) then
        Emit(Ins(opImport, Dest, R, R + 1) or (QWord(L) shl 56))
      else Emit(Ins(opImport, Dest, R, $FFFF) or (QWord(L) shl 56));
      FreeTo(Save);
    end
    else if E is TGocciaImportMetaExpression then
    begin
      if Goal <> 3 then RaiseEarlyError('Cannot use ''import.meta'' outside a module', E);
      Emit(Ins(opImportMeta, Dest, 0, 0));
    end
    { super outside a property access or call (super.#x included): 15.7.1 / 13.3.7 early errors }
    else if E is TGocciaSuperExpression then
      RaiseEarlyError('''super'' keyword unexpected here', E)
    else if E is TGocciaIsExpression then CompileIs(TGocciaIsExpression(E), Dest)
    else if E is TGocciaMatchExpression then CompileMatch(TGocciaMatchExpression(E), Dest)
    else
    RaiseUnsupported('expression', E);
  end;
end;

{ fall through when E is truthy; add jumps taken when falsy }
procedure TCompiler.BranchFalse(E: TGocciaExpression; var L: TJumpList);
var Save, A, B: Integer; BE: TGocciaBinaryExpression; TrueL: TJumpList; Op: TOp; V: TValue;
begin
  Save := FS.FreeReg;
  if (E is TGocciaUnaryExpression) and (TGocciaUnaryExpression(E).Operator = gttNot) then
  begin
    BranchTrue(TGocciaUnaryExpression(E).Operand, L);
    Exit;
  end;
  { under coverage a logical operator is compiled as an expression (CompileBinary): its leaves carry the counters of
    Istanbul's binary-expr branch }
  if (E is TGocciaBinaryExpression) and not (CompileCoverage and
     (TGocciaBinaryExpression(E).Operator in [gttAnd, gttOr])) then
  begin
    BE := TGocciaBinaryExpression(E);
    case BE.Operator of
      gttAnd:
        begin
          BranchFalse(BE.Left, L);
          BranchFalse(BE.Right, L);
          Exit;
        end;
      gttOr:
        begin
          SetLength(TrueL, 0);
          BranchTrue(BE.Left, TrueL);
          BranchFalse(BE.Right, L);
          PatchListHere(TrueL);
          Exit;
        end;
      gttLess, gttLessEqual, gttGreater, gttGreaterEqual, gttEqual, gttNotEqual:
        begin
          A := ExprAny(BE.Left);
          if (A < Save) and OperandMayChange(A, BE.Right) then
          begin
            B := AllocReg;
            Emit(Ins(opMov, B, A, 0));
            A := B;
          end;
          B := ExprAny(BE.Right);
          case BE.Operator of
            gttLess: Op := opJNLt;
            gttLessEqual: Op := opJNLe;
            gttGreater: Op := opJNGt;
            gttGreaterEqual: Op := opJNGe;
            gttEqual: Op := opJNSEq;
          else Op := opJSEq;
          end;
          AddJump(L, EmitJ(Op, A, B));
          FreeTo(Save);
          Exit;
        end;
    end;
  end;
  A := ExprAny(E);
  AddJump(L, EmitJ(opJF, A, 0));
  FreeTo(Save);
end;

procedure TCompiler.BranchTrue(E: TGocciaExpression; var L: TJumpList);
var Save, A: Integer; BE: TGocciaBinaryExpression; FalseL: TJumpList;
begin
  Save := FS.FreeReg;
  if (E is TGocciaUnaryExpression) and (TGocciaUnaryExpression(E).Operator = gttNot) then
  begin
    BranchFalse(TGocciaUnaryExpression(E).Operand, L);
    Exit;
  end;
  if (E is TGocciaBinaryExpression) and not (CompileCoverage and
     (TGocciaBinaryExpression(E).Operator in [gttAnd, gttOr])) then
  begin
    BE := TGocciaBinaryExpression(E);
    case BE.Operator of
      gttOr:
        begin
          BranchTrue(BE.Left, L);
          BranchTrue(BE.Right, L);
          Exit;
        end;
      gttAnd:
        begin
          SetLength(FalseL, 0);
          BranchFalse(BE.Left, FalseL);
          BranchTrue(BE.Right, L);
          PatchListHere(FalseL);
          Exit;
        end;
    end;
  end;
  A := ExprAny(E);
  AddJump(L, EmitJ(opJT, A, 0));
  FreeTo(Save);
end;

{ ---------------- destructuring ---------------- }

procedure TCompiler.BindPattern(P: TGocciaDestructuringPattern; Src: Integer; Declare: Boolean; IsConst: Boolean);
type
  TRef = record Kind, O, K: Integer; Name: TNameRef; end;   { Kind 0: none, 1 named property (K the IC), 2 computed,
                                               3 private, 4 super (EvalSuperRef: O the base, K the key operand), 5 a
                                               name (Name its reference) }
var Save, V, It, I, J, K, Tmp, Exc, H, RS: Integer; OP: TGocciaObjectDestructuringPattern; AP: TGocciaArrayDestructuringPattern;
  Prop: TGocciaDestructuringProperty; Name: UnicodeString; Keys, CompKeys: array of Integer; R: Integer; HasRest: Boolean;
  Ref: TRef; Idx: Boolean; Slow, Done, Stepped, Fast, Leave: Integer;
  { an exported const's initialization (NsInitializing) is its stores alone, not the defaults and keys in between }
  InitStores: Boolean;
  { 13.15.5.5 / 13.15.5.6: an assignment target that is not a pattern is evaluated (its reference: the base and the
    key, not yet ToPropertyKey'd) before the value is read; PutValue comes after the initializer }
  function EvalRef(Pat: TGocciaDestructuringPattern): TRef;
  var X: TGocciaExpression; M: TGocciaMemberExpression;
  begin
    Result.Kind := 0;
    if Declare then Exit;
    if Pat is TGocciaRestDestructuringPattern then Pat := TGocciaRestDestructuringPattern(Pat).Argument;
    if Pat is TGocciaAssignmentDestructuringPattern then Pat := TGocciaAssignmentDestructuringPattern(Pat).Left;
    { a name that a with object or the global environment can hold: ResolveBinding before the value is read }
    if Pat is TGocciaIdentifierDestructuringPattern then
    begin
      if not NeedsResolve(TGocciaIdentifierDestructuringPattern(Pat).Name) then Exit;
      ResolveName(TGocciaIdentifierDestructuringPattern(Pat).Name, Pat, Result.Name);
      Result.Kind := 5;
      Exit;
    end;
    if Pat is TGocciaMemberExpressionDestructuringPattern then
    begin
      X := TGocciaMemberExpressionDestructuringPattern(Pat).Expression;
      if not (X is TGocciaMemberExpression) then Exit;
      M := TGocciaMemberExpression(X);
      if M.ObjectExpr is TGocciaSuperExpression then
      begin
        if M.Computed then EvalSuperRef('', M.PropertyExpression, Result.O, Result.K, M.ObjectExpr)
        else EvalSuperRef(M.PropertyName, nil, Result.O, Result.K, M.ObjectExpr);
        Result.Kind := 4;
        Exit;
      end;
      Result.O := AllocReg;
      ExprTo(M.ObjectExpr, Result.O);
      if M.Computed then
      begin
        Result.K := AllocReg;
        ExprTo(M.PropertyExpression, Result.K);
        Result.Kind := 2;
      end
      else
      begin
        Result.K := NewIC(M.PropertyName);
        Result.Kind := 1;
      end;
    end
    else if Pat is TGocciaPrivateMemberExpressionDestructuringPattern then
    begin
      X := TGocciaPrivateMemberExpressionDestructuringPattern(Pat).Expression;
      Result.O := AllocReg;
      ExprTo(TGocciaPrivateMemberExpression(X).ObjectExpr, Result.O);
      Result.K := AllocReg;
      LoadIdent(PrivKeyName(TGocciaPrivateMemberExpression(X).PrivateName), Result.K, X);
      Result.Kind := 3;
    end;
  end;
  function IsRefTarget(Pat: TGocciaDestructuringPattern): Boolean;
  begin
    if Pat is TGocciaAssignmentDestructuringPattern then Pat := TGocciaAssignmentDestructuringPattern(Pat).Left;
    Result := not Declare and ((Pat is TGocciaMemberExpressionDestructuringPattern) or
      (Pat is TGocciaPrivateMemberExpressionDestructuringPattern) or
      ((Pat is TGocciaIdentifierDestructuringPattern) and
       NeedsResolve(TGocciaIdentifierDestructuringPattern(Pat).Name)));
  end;
  procedure PutRef(const Rf: TRef; ValReg: Integer);
  begin
    case Rf.Kind of
      1: Emit(Ins(opSetProp, Rf.O, ValReg, Rf.K));
      2: Emit(Ins(opSetElem, Rf.O, Rf.K, ValReg));
      3: Emit(Ins(opSetPriv, Rf.O, ValReg, Rf.K));
      4: Emit(Ins(opSetSuperB, ValReg, Rf.O, Rf.K));
    end;
  end;
  { 13.15.5.5 / 13.15.5.6 / 8.4.3 / 8.4.4 / 8.4.5: NamedEvaluation of an assignment pattern's default runs
    only when IsAnonymousFunctionDefinition of the initializer and IsIdentifierRef of the target are both
    true (a parenthesized target is not an IdentifierRef) }
  procedure CompilePatternDefault(AD: TGocciaAssignmentDestructuringPattern; ValReg: Integer);
  begin
    if (AD.Left is TGocciaIdentifierDestructuringPattern) and not AD.Left.Parenthesized and
       { a namespace's export is a property target in tsc's emit, which names no function }
       not ((WithCount > 0) and (WithsFor(TGocciaIdentifierDestructuringPattern(AD.Left).Name, WithIdxScratch) > 0) and
            (WithKinds[WithIdxScratch[0]] = 5)) then
      ExprToNamed(AD.Right, ValReg, TGocciaIdentifierDestructuringPattern(AD.Left).Name)
    else
      ExprTo(AD.Right, ValReg);
  end;
  procedure Target(Pat: TGocciaDestructuringPattern; ValReg: Integer; const Rf: TRef);
  var Sk: Integer; AD: TGocciaAssignmentDestructuringPattern; Rg: Integer;
  begin
    if Rf.Kind = 5 then
    begin
      { 13.15.5.5 / 13.15.5.6: a name resolved before the value was read; PutValue last }
      if Pat is TGocciaAssignmentDestructuringPattern then
      begin
        AD := TGocciaAssignmentDestructuringPattern(Pat);
        Sk := EmitJ(opJNotUndef, ValReg, 0);
        if CompileCoverage then CovPatternDefault(AD);
        CompilePatternDefault(AD, ValReg);
        PatchHere(Sk);
        NsInitializing := InitStores;
        StoreIdentRef(TGocciaIdentifierDestructuringPattern(AD.Left).Name, Rf.Name, ValReg);
        NsInitializing := False;
      end
      else
      begin
        if Pat is TGocciaRestDestructuringPattern then Pat := TGocciaRestDestructuringPattern(Pat).Argument;
        NsInitializing := InitStores;
        StoreIdentRef(TGocciaIdentifierDestructuringPattern(Pat).Name, Rf.Name, ValReg);
        NsInitializing := False;
      end;
    end
    else if Rf.Kind <> 0 then
    begin
      if Pat is TGocciaAssignmentDestructuringPattern then
      begin
        Sk := EmitJ(opJNotUndef, ValReg, 0);
        if CompileCoverage then CovPatternDefault(TGocciaAssignmentDestructuringPattern(Pat));
        ExprTo(TGocciaAssignmentDestructuringPattern(Pat).Right, ValReg);
        PatchHere(Sk);
      end;
      PutRef(Rf, ValReg);
    end
    else if Pat is TGocciaAssignmentDestructuringPattern then
    begin
      AD := TGocciaAssignmentDestructuringPattern(Pat);
      Sk := EmitJ(opJNotUndef, ValReg, 0);
      if CompileCoverage then CovPatternDefault(AD);
      CompilePatternDefault(AD, ValReg);
      PatchHere(Sk);
      Target(AD.Left, ValReg, Rf);
    end
    else if Pat is TGocciaIdentifierDestructuringPattern then
    begin
      Name := TGocciaIdentifierDestructuringPattern(Pat).Name;
      if Declare then
      begin
        Rg := DeclareLocal(Name, IsConst, Pat);
        Emit(Ins(opMov, Rg, ValReg, 0));
        { a pattern parameter's binding is initialized now: a later default of the same pattern reads it }
        if ParamInTDZ(Name, Rg) then FS.ParamTDZ.Delete(FS.ParamTDZ.IndexOf(Name));
        { and any declared name: code compiled after this binds reads it without a TDZ check, and a suspension
          later does not treat its register as unwritten (ClearDeadAtSuspension) }
        MarkInitialized(Name);
      end
      else
      begin
        NsInitializing := InitStores;
        StoreIdent(Name, ValReg, False, Pat);
        NsInitializing := False;
      end;
    end
    else if Pat is TGocciaMemberExpressionDestructuringPattern then
      AssignToTarget(TGocciaMemberExpressionDestructuringPattern(Pat).Expression, ValReg)
    else if Pat is TGocciaPrivateMemberExpressionDestructuringPattern then
      AssignToTarget(TGocciaPrivateMemberExpressionDestructuringPattern(Pat).Expression, ValReg)
    else
    begin
      NsInitializing := InitStores;
      BindPattern(Pat, ValReg, Declare, IsConst);
      NsInitializing := False;
    end;
  end;
begin
  if NativeStackPosition < StackFloor then RaiseStackExhausted(P);
  InitStores := NsInitializing;
  NsInitializing := False;
  { declared names get their registers before any temporary is taken }
  if Declare then DeclarePatternNames(P, IsConst);
  Save := FS.FreeReg;
  if P is TGocciaObjectDestructuringPattern then
  begin
    OP := TGocciaObjectDestructuringPattern(P);
    { 14.3.3.1 / 13.15.5.1 early errors: a rest property is last and is a plain target, with no initializer }
    for I := 0 to OP.Properties.Count - 1 do
      if OP.Properties[I].Pattern is TGocciaRestDestructuringPattern then
      begin
        if I < OP.Properties.Count - 1 then RaiseEarlyError('Rest element must be last element', OP.Properties[I].Pattern);
        if (TGocciaRestDestructuringPattern(OP.Properties[I].Pattern).Argument is TGocciaObjectDestructuringPattern) or
           (TGocciaRestDestructuringPattern(OP.Properties[I].Pattern).Argument is TGocciaArrayDestructuringPattern) or
           (TGocciaRestDestructuringPattern(OP.Properties[I].Pattern).Argument is TGocciaAssignmentDestructuringPattern) then
          RaiseEarlyError('`...` must be followed by an assignable reference in assignment contexts',
            OP.Properties[I].Pattern);
      end;
    SetLength(Keys, 0);
    SetLength(CompKeys, 0);
    HasRest := (OP.Properties.Count > 0) and (OP.Properties[OP.Properties.Count - 1].Pattern is TGocciaRestDestructuringPattern);
    { the first property read does the check, unless a key expression or a reference is evaluated before it }
    if (OP.Properties.Count > 0) and not OP.Properties[0].Computed and IsRefTarget(OP.Properties[0].Pattern) then
    begin
      { the first property's read, for its message, where there is nothing to read from }
      V := AllocReg;
      J := EmitJ(opJNotNullish, Src, 0);
      Emit(Ins(opGetProp, V, Src, NewIC(OP.Properties[0].Key)));
      PatchHere(J);
      FreeTo(V);
    end
    else if (OP.Properties.Count = 0) or OP.Properties[0].Computed or
       (OP.Properties[0].Pattern is TGocciaRestDestructuringPattern) then
    begin
      { 14.3.3.1 / 8.6.2: RequireObjectCoercible, with no property read to do it }
      V := AllocReg;
      Emit(Ins(opMov, V, Src, 0));
      Emit(Ins(opWithObj, V, 0, 0));
      FreeTo(V);
    end;
    for I := 0 to OP.Properties.Count - 1 do
    begin
      Prop := OP.Properties[I];
      if Prop.Computed and HasRest and not (Prop.Pattern is TGocciaRestDestructuringPattern) then
      begin
        { 14.3.3.1 RestBindingInitialization excludes this key too: its register stays allocated }
        K := AllocReg;
        ExprTo(Prop.KeyExpression, K);
        Emit(Ins(opToPropKey, K, K, 0));
        SetLength(CompKeys, Length(CompKeys) + 1);
        CompKeys[High(CompKeys)] := K;
        RS := FS.FreeReg;
        Ref := EvalRef(Prop.Pattern);
        V := AllocReg;
        Emit(Ins(opGetElem, V, Src, K));
        Target(Prop.Pattern, V, Ref);
        FreeTo(RS);
        Continue;
      end;
      RS := FS.FreeReg;
      if Prop.Computed and not (Prop.Pattern is TGocciaRestDestructuringPattern) then
      begin
        K := AllocReg;
        ExprTo(Prop.KeyExpression, K);
        Emit(Ins(opToPropKey, K, K, 0));
      end;
      Ref := EvalRef(Prop.Pattern);
      V := AllocReg;
      if Prop.Pattern is TGocciaRestDestructuringPattern then
      begin
        Emit(Ins(opNewObj, V, 0, 4));
        { 14.3.3.3 RestBindingInitialization: CopyDataProperties with the keys already bound excluded (they are
          neither read nor asked for their descriptors); C: the excluded keys' array register + 1 }
        if Length(Keys) + Length(CompKeys) = 0 then Emit(Ins(opCopyDataProps, V, Src, 0))
        else
        begin
          Tmp := AllocReg;
          K := AllocRegs(Length(Keys) + Length(CompKeys));
          for J := 0 to High(Keys) do Emit(Ins(opLoadK, K + J, 0, Keys[J]));
          for J := 0 to High(CompKeys) do Emit(Ins(opMov, K + Length(Keys) + J, CompKeys[J], 0));
          Emit(Ins(opNewArr, Tmp, Length(Keys) + Length(CompKeys), K));
          Emit(Ins(opCopyDataProps, V, Src, Tmp + 1));
        end;
        Target(TGocciaRestDestructuringPattern(Prop.Pattern).Argument, V, Ref);
      end
      else
      begin
        if Prop.Computed then
          Emit(Ins(opGetElem, V, Src, K))
        else
        begin
          Emit(Ins(opGetProp, V, Src, NewIC(Prop.Key)));
          SetLength(Keys, Length(Keys) + 1);
          Keys[High(Keys)] := AtomConst(Prop.Key);
        end;
        Target(Prop.Pattern, V, Ref);
      end;
      FreeTo(RS);
    end;
  end
  else if P is TGocciaArrayDestructuringPattern then
  begin
    AP := TGocciaArrayDestructuringPattern(P);
    { 14.3.3 / 13.15.5 early errors: a rest element is last and has no initializer }
    for I := 0 to AP.Elements.Count - 1 do
      if AP.Elements[I] is TGocciaRestDestructuringPattern then
      begin
        if I < AP.Elements.Count - 1 then RaiseEarlyError('Rest element must be last element', AP.Elements[I]);
        if TGocciaRestDestructuringPattern(AP.Elements[I]).Argument is TGocciaAssignmentDestructuringPattern then
          RaiseEarlyError(SErrorRestElementDefault, AP.Elements[I]);
      end;
    { a declaration of plain names (no default, rest or nested pattern): when Src is an array an intrinsic
      iterator would read the same way (opJNotArrIdx), its first elements read by index, then bound; neither the
      reads nor the bindings run code, so no step is observable apart from the values bound }
    Idx := Declare and (AP.Elements.Count > 0) and (AP.Elements.Count <= 16);
    if Idx then
      for I := 0 to AP.Elements.Count - 1 do
        if (AP.Elements[I] <> nil) and not (AP.Elements[I] is TGocciaIdentifierDestructuringPattern) then
          Idx := False;
    if Idx then
    begin
      Slow := EmitJ(opJNotArrIdx, Src, AP.Elements.Count);
      RS := FS.FreeReg;
      K := AllocReg;
      V := AllocRegs(AP.Elements.Count);
      for I := 0 to AP.Elements.Count - 1 do
        if AP.Elements[I] <> nil then
        begin
          LoadNumber(I, K);
          Emit(Ins(opGetElem, V + I, Src, K));
        end;
      Ref.Kind := 0;
      for I := 0 to AP.Elements.Count - 1 do
        if AP.Elements[I] <> nil then Target(AP.Elements[I], V + I, Ref);
      FreeTo(RS);
      Done := EmitJ(opJmp, 0, 0);
      PatchHere(Slow);
    end;
    It := AllocReg;
    AllocReg;   { the iterator record's next method }
    Exc := AllocReg;
    Emit(Ins(opGetIter, It, Src, 0));
    Stepped := -1;
    for I := 0 to AP.Elements.Count - 1 do
      if AP.Elements[I] = nil then
      begin
        { whether a hole's step needs its result object: not from an engine iterator, which makes a plain one no code
          could observe, so opIterNext takes that step without it }
        Stepped := AllocReg;
        Emit(Ins(opLoadTrue, Stepped, 0, 0));
        J := EmitJ(opJNotArrIdx, It + 1, 0);
        K := EmitJ(opJNotArrIdx, It, 0);
        Emit(Ins(opLoadFalse, Stepped, 0, 0));
        PatchHere(J);
        PatchHere(K);
        Break;
      end;
    { 8.6.2 BindingInitialization / 13.15.5 DestructuringAssignmentEvaluation: an abrupt element closes the
      iterator unless it is done }
    H := Emit(Ins(opTry, Exc, 1, 0));
    for I := 0 to AP.Elements.Count - 1 do
    begin
      RS := FS.FreeReg;
      Ref.Kind := 0;
      if AP.Elements[I] <> nil then Ref := EvalRef(AP.Elements[I]);
      V := AllocReg;
      if (AP.Elements[I] <> nil) and (AP.Elements[I] is TGocciaRestDestructuringPattern) then
      begin
        Emit(Ins(opNewArr, V, 0, 0));
        Tmp := AllocReg;
        J := Here;
        K := Emit(Ins(opIterNext, Tmp, It, 0));
        Emit(Ins(opArrPush, V, Tmp, 0));
        PatchTo(EmitJ(opJmp, 0, 0), J);
        PatchHere(K);
        Target(TGocciaRestDestructuringPattern(AP.Elements[I]).Argument, V, Ref);
      end
      else if AP.Elements[I] = nil then
      begin
        { a hole is IteratorStep (7.4.9): next() and the result's done, but not its value, which opIterNext reads.
          The record is done while either can throw, so neither closes the iterator }
        Fast := EmitJ(opJF, Stepped, 0);
        K := EmitJ(opJUndef, It, 0);
        Tmp := AllocReg;
        Emit(Ins(opIterCallNext, V, It, 0));
        Emit(Ins(opMov, Tmp, It, 0));
        Emit(Ins(opLoadUndef, It, 0, 0));
        Emit(Ins(opIterCheckObj, V, 0, 0));
        Emit(Ins(opGetProp, V, V, NewIC('done')));
        J := EmitJ(opJT, V, 0);
        Emit(Ins(opMov, It, Tmp, 0));
        Leave := EmitJ(opJmp, 0, 0);
        PatchHere(Fast);
        PatchHere(Emit(Ins(opIterNext, V, It, 0)));
        PatchHere(K);
        PatchHere(J);
        PatchHere(Leave);
      end
      else
      begin
        Emit(Ins(opLoadUndef, V, 0, 0));
        K := Emit(Ins(opIterNext, V, It, 0));
        PatchHere(K);   { exhausted: value stays undefined }
        Target(AP.Elements[I], V, Ref);
      end;
      FreeTo(RS);
    end;
    Emit(Ins(opEndTry, 0, 0, 0));
    Emit(Ins(opIterClose, It, 0, 0));
    K := EmitJ(opJmp, 0, 0);
    PatchHere(H);
    Emit(Ins(opIterCloseThrow, It, Exc, 1));
    Emit(Ins(opThrow, Exc, 0, 0));
    PatchHere(K);
    if Idx then PatchHere(Done);
  end
  else if P is TGocciaIdentifierDestructuringPattern then
  begin
    Name := TGocciaIdentifierDestructuringPattern(P).Name;
    if Declare then
    begin
      R := DeclareLocal(Name, IsConst, P);
      Emit(Ins(opMov, R, Src, 0));
      MarkInitialized(Name);
    end
    else
    begin
      NsInitializing := InitStores;
      StoreIdent(Name, Src, False, P);
      NsInitializing := False;
    end;
  end
  else if P is TGocciaAssignmentDestructuringPattern then
  begin
    V := AllocReg;
    Emit(Ins(opMov, V, Src, 0));
    J := EmitJ(opJNotUndef, V, 0);
    if CompileCoverage then CovPatternDefault(TGocciaAssignmentDestructuringPattern(P));
    CompilePatternDefault(TGocciaAssignmentDestructuringPattern(P), V);
    PatchHere(J);
    NsInitializing := InitStores;
    BindPattern(TGocciaAssignmentDestructuringPattern(P).Left, V, Declare, IsConst);
    NsInitializing := False;
  end
  else if P is TGocciaMemberExpressionDestructuringPattern then
    AssignToTarget(TGocciaMemberExpressionDestructuringPattern(P).Expression, Src)
  else if P is TGocciaPrivateMemberExpressionDestructuringPattern then
    AssignToTarget(TGocciaPrivateMemberExpressionDestructuringPattern(P).Expression, Src)
  else
    raise ECompileError.Create('unsupported pattern ' + P.ClassName);
  FreeTo(Save);
  NsInitializing := InitStores;
end;

{ ---------------- entry ---------------- }

{ ---------------- modules (goal 3) ---------------- }

constructor TNameIndex.Create(AList: TStringList);
begin
  inherited Create;
  FList := AList;
end;

destructor TNameIndex.Destroy;
begin
  FMap.Free;
  inherited Destroy;
end;

procedure TNameIndex.Reset;
begin
  if FMap <> nil then FMap.Clear;
  FIndexed := 0;
end;

function TNameIndex.IndexOf(const S: AnsiString; out Probes: Integer): Integer;
var I: Integer;
begin
  if FList.Count < NAME_INDEX_MIN_COUNT then
  begin
    Result := FList.IndexOf(S);
    if Result < 0 then Probes := FList.Count else Probes := Result + 1;
    Exit;
  end;
  if FMap = nil then FMap := TDictionary<RawByteString, Integer>.Create(TSeededRawByteStringComparer.Create);
  { the strings added since the last search; the first index of a string stays its answer }
  for I := FIndexed to FList.Count - 1 do
    if not FMap.ContainsKey(FList[I]) then FMap.Add(FList[I], I);
  FIndexed := FList.Count;
  Probes := 1;
  if not FMap.TryGetValue(S, Result) then Result := -1;
end;

procedure CountModuleNameLookup(Probes: Integer);
var P: TGocciaCompileProfiler;
begin
  P := TGocciaCompileProfiler.Instance;
  if P <> nil then P.CountUnattributedLookup(ccModuleNameLookups, ccModuleNameProbes, Probes);
end;

type
  TModEntryArray = array of TModEntry;

{ the first entry of Entries named Name through Index, the table of Entries' names, which is built here when Entries is
  not the array it was last built from. It is no TNameIndex: that one follows a list of strings while the compile
  appends to it, a search between every two appends, and this one reads an array of records the compile, the loader
  of a bytecode file or of a data file has finished before anything searches it. A table per append would cost what
  the walk did. The arrays are final before the first search; the address and length kept here cost two compares
  and are a cheap check against an array that was assigned anew, not against a name written in place }
function FindModEntry(const Entries: TModEntryArray; const Name: UnicodeString;
  var Index: TOrderedStringMap<Integer>; var Indexed: Pointer; var IndexLen: Integer;
  out Probes: Integer): Integer;
var I: Integer;
begin
  if Length(Entries) < NAME_INDEX_MIN_COUNT then
  begin
    for I := 0 to High(Entries) do
      if Entries[I].ExportName = Name then
      begin
        Probes := I + 1;
        Exit(I);
      end;
    Probes := Length(Entries);
    Exit(-1);
  end;
  if (Index = nil) or (Indexed <> Pointer(Entries)) or (IndexLen <> Length(Entries)) then
  begin
    if Index = nil then Index := TOrderedStringMap<Integer>.Create else Index.Clear;
    for I := 0 to High(Entries) do
      if not Index.ContainsKey(Entries[I].ExportName) then Index.Add(Entries[I].ExportName, I);
    Indexed := Pointer(Entries);
    IndexLen := Length(Entries);
  end;
  Probes := 1;
  if not Index.TryGetValue(Name, Result) then Result := -1;
end;

destructor TModuleInfo.Destroy;
begin
  FLocalIndex.Free;
  FIndirectIndex.Free;
  FRequestIndex.Free;
  FPhaseIndex.Free;
  inherited Destroy;
end;

function TModuleInfo.FindLocalExport(const Name: UnicodeString; out Probes: Integer): Integer;
begin
  Result := FindModEntry(TModEntryArray(LocalExports), Name, FLocalIndex, FLocalIndexed, FLocalIndexLen, Probes);
end;

function TModuleInfo.FindIndirectExport(const Name: UnicodeString; out Probes: Integer): Integer;
begin
  Result := FindModEntry(TModEntryArray(IndirectExports), Name, FIndirectIndex, FIndirectIndexed, FIndirectIndexLen,
    Probes);
end;

{ a search among a module's requests made while it is compiled, in the record of the function open at the time }
procedure CountModuleRequest(Probes: Integer);
var P: TGocciaCompileProfiler;
begin
  P := TGocciaCompileProfiler.Instance;
  if P <> nil then P.CountLookup(ccModuleRequestLookups, ccModuleRequestProbes, Probes);
end;

procedure CountModuleRequestLookup(Probes: Integer);
var P: TGocciaCompileProfiler;
begin
  P := TGocciaCompileProfiler.Instance;
  if P <> nil then P.CountUnattributedLookup(ccModuleRequestLookups, ccModuleRequestProbes, Probes);
end;

procedure CountModuleRecordLookup(Probes: Integer);
var P: TGocciaCompileProfiler;
begin
  P := TGocciaCompileProfiler.Instance;
  if P <> nil then P.CountUnattributedLookup(ccModuleRecordLookups, ccModuleRecordProbes, Probes);
end;

function TModuleInfo.FindRequest(const R: UnicodeString; out Probes: Integer): Integer;
var I: Integer;
begin
  if Length(Requests) < NAME_INDEX_MIN_COUNT then
  begin
    for I := 0 to High(Requests) do
      if Requests[I] = R then
      begin
        Probes := I + 1;
        Exit(I);
      end;
    Probes := Length(Requests);
    Exit(-1);
  end;
  if (FRequestIndex = nil) or (FRequestIndexed <> Pointer(Requests)) or (FRequestIndexLen <> Length(Requests)) then
  begin
    if FRequestIndex = nil then FRequestIndex := TOrderedStringMap<Integer>.Create else FRequestIndex.Clear;
    for I := 0 to High(Requests) do
      if not FRequestIndex.ContainsKey(Requests[I]) then FRequestIndex.Add(Requests[I], I);
    FRequestIndexed := Pointer(Requests);
    FRequestIndexLen := Length(Requests);
  end;
  Probes := 1;
  if not FRequestIndex.TryGetValue(R, Result) then Result := -1;
end;

function TModuleInfo.PhaseIndexCurrent: Boolean;
begin
  Result := (FPhaseIndex <> nil) and (FPhaseIndexed = Pointer(EvalOrder)) and (FPhaseIndexLen = Length(EvalOrder));
end;

function TModuleInfo.RequestPhases(const R: UnicodeString; out Probes: Integer): Integer;
var I, Phases: Integer;
begin
  if Length(EvalOrder) < NAME_INDEX_MIN_COUNT then
  begin
    Result := 0;
    for I := 0 to High(EvalOrder) do
      if EvalOrder[I].Req = R then
        if EvalOrder[I].Eager then Result := Result or PHASE_EAGER else Result := Result or PHASE_DEFERRED;
    Probes := Length(EvalOrder);
    Exit;
  end;
  if not PhaseIndexCurrent then
  begin
    if FPhaseIndex = nil then FPhaseIndex := TOrderedStringMap<Integer>.Create else FPhaseIndex.Clear;
    for I := 0 to High(EvalOrder) do
    begin
      if not FPhaseIndex.TryGetValue(EvalOrder[I].Req, Phases) then Phases := 0;
      if EvalOrder[I].Eager then Phases := Phases or PHASE_EAGER else Phases := Phases or PHASE_DEFERRED;
      FPhaseIndex.AddOrSetValue(EvalOrder[I].Req, Phases);
    end;
    FPhaseIndexed := Pointer(EvalOrder);
    FPhaseIndexLen := Length(EvalOrder);
  end;
  Probes := 1;
  if not FPhaseIndex.TryGetValue(R, Result) then Result := 0;
end;

{ EvalOrder's entry for R in Phase appended, and the table of phases kept when it was current }
procedure TModuleInfo.AppendPhase(const R: UnicodeString; Phase: Integer);
var Kept: Boolean; Phases: Integer;
begin
  Kept := PhaseIndexCurrent;
  SetLength(EvalOrder, Length(EvalOrder) + 1);
  EvalOrder[High(EvalOrder)].Req := R;
  EvalOrder[High(EvalOrder)].Eager := Phase = PHASE_EAGER;
  if not Kept then Exit;
  if not FPhaseIndex.TryGetValue(R, Phases) then Phases := 0;
  FPhaseIndex.AddOrSetValue(R, Phases or Phase);
  FPhaseIndexed := Pointer(EvalOrder);
  FPhaseIndexLen := Length(EvalOrder);
end;

procedure TModuleInfo.AddEager(const R: UnicodeString);
begin
  if IsEager(R) then Exit;
  AppendPhase(R, PHASE_EAGER);
end;

procedure TModuleInfo.AddDeferred(const R: UnicodeString);
var Probes: Integer; Phases: Integer;
begin
  Phases := RequestPhases(R, Probes);
  CountModuleRequest(Probes);
  if Phases and PHASE_DEFERRED = 0 then AppendPhase(R, PHASE_DEFERRED);
end;

function TModuleInfo.IsEager(const R: UnicodeString): Boolean;
var Probes: Integer;
begin
  Result := RequestPhases(R, Probes) and PHASE_EAGER <> 0;
  CountModuleRequest(Probes);
end;

procedure TModuleInfo.AddRequest(const R: UnicodeString; Line, Column: Integer);
var Probes: Integer; Found, Kept: Boolean;
begin
  Found := FindRequest(R, Probes) >= 0;
  CountModuleRequest(Probes);
  if Found then Exit;
  Kept := (FRequestIndex <> nil) and (FRequestIndexed = Pointer(Requests)) and (FRequestIndexLen = Length(Requests));
  SetLength(Requests, Length(Requests) + 1);
  Requests[High(Requests)] := R;
  SetLength(RequestLines, Length(Requests));
  SetLength(RequestColumns, Length(Requests));
  RequestLines[High(Requests)] := Line;
  RequestColumns[High(Requests)] := Column;
  if not Kept then Exit;
  FRequestIndex.Add(R, High(Requests));
  FRequestIndexed := Pointer(Requests);
  FRequestIndexLen := Length(Requests);
end;

function TCompiler.ModImportsVisible: Boolean;
begin
  Result := (Goal = 3) or EvalModImports;
end;

function TCompiler.ModImportSlot(const N: UnicodeString): Integer;
begin
  if ModImportNames = nil then Exit(-1);
  Result := ModImportIndexOf(AnsiString(N));
end;

function TCompiler.ModImportIndexOf(const N: AnsiString): Integer;
var Probes: Integer;
begin
  if ModImportNames = nil then Exit(-1);
  if (ModImportIndex = nil) or (ModImportIndex.List <> ModImportNames) then
  begin
    FreeAndNil(ModImportIndex);
    ModImportIndex := TNameIndex.Create(ModImportNames);
  end;
  Result := ModImportIndex.IndexOf(N, Probes);
  CountModuleName(Probes);
end;

procedure TCompiler.CountModuleName(Probes: Integer);
begin
  if Prof <> nil then Prof.CountLookup(ccModuleNameLookups, ccModuleNameProbes, Probes);
end;

{ an import binding: the exporter's cell, read through this module's cell table (the %modcells parameter of the
  module function, an upvalue in nested functions). Its read goes through the import's cache register (opModGetC,
  in a nested function the register's upvalue with opModGetUC), which holds the value once the read found an
  immutable binding initialized (16.2.1.7.3.1 InitializeEnvironment: an export const's binding is
  CreateImmutableBinding's, and 9.1.1.5.1 GetBindingValue reads an indirect binding through its target, so its
  value never changes once it is not the hole); any other binding is read from its cell each time }
procedure TCompiler.EmitModGet(Slot: Integer; Dest: Integer);
var T, C, U: Integer;
begin
  { the module function's own %modcells parameter is read in place: no copy into a temporary first }
  if ResolveLocal(FS, '%modcells', T) then
  begin
    if (Slot < MODCACHE_LIMIT) and ResolveLocal(FS, ModCacheName(Slot), C) and (C < MODCACHE_LIMIT) then
      Emit(Ins(opModGetC, Dest, T, Slot or (C shl 12)))
    else
    begin
      if Slot > MAX_C_INDEX then
        raise ECompileError.Create('Too many module bindings: more than 16777216');
      Emit(Ins(opModGet, Dest, T, Slot));
    end;
    Exit;
  end;
  if Slot < MODCACHE_LIMIT then
  begin
    C := ResolveUpval(FS, ModCacheName(Slot));
    if (C >= 0) and (C <= MAX_B_INDEX) then
    begin
      U := ResolveUpval(FS, '%modcells');
      if (U >= 0) and (U < MODCACHE_LIMIT) then
      begin
        Emit(Ins(opModGetUC, Dest, C, Slot or (U shl 12)));
        Exit;
      end;
    end;
  end;
  if Slot > MAX_C_INDEX then
    raise ECompileError.Create('Too many module bindings: more than 16777216');
  T := AllocReg;
  LoadIdentInternal('%modcells', T);
  Emit(Ins(opModGet, Dest, T, Slot));
  FreeTo(T);
end;

{ a cache register for each import of the module function, the hole until a read fills it (EmitModGet); declared
  first, so suspensions keep them (they sit below every temporary) and the hoisted functions capture them }
procedure TCompiler.EmitModuleCaches;
var I, R: Integer;
begin
  if ModImportNames = nil then Exit;
  for I := 0 to Min(ModImportNames.Count, MODCACHE_LIMIT) - 1 do
  begin
    R := DeclareLocalInternal(ModCacheName(I), False);
    Emit(Ins(opLoadHole, R, 0, 0));
  end;
end;

{ 16.2.1.6.4 InitializeEnvironment, the module's own part: after FunctionDeclarationInstantiation of its top level
  (HoistBlock), the default export's binding and every exported local's register become cells of the table }
procedure TCompiler.EmitModulePrologue;
var TR, R, I: Integer; D: TGocciaExportDefaultDeclaration; T: PFuncTemplate;
begin
  ResolveLocal(FS, '%modcells', TR);
  D := ModDefault;
  if Assigned(D) then
  begin
    if not ResolveLocal(FS, D.LocalName, R) then R := DeclareLocal(D.LocalName, False, D);
    if D.IsDirectDeclaration and (D.Expression is TGocciaFunctionExpression) then
    begin
      { a function declaration: its name is the (mutable) module binding, not a self binding }
      with TGocciaFunctionExpression(D.Expression) do
      begin
        if CompileCoverage then
        begin
          if D.LocalName = GOCCIA_DEFAULT_EXPORT_BINDING then CovFunctionNote(Span, -1, '')
          else CovFunctionNote(Span, -1, D.LocalName);
        end;
        if D.LocalName = GOCCIA_DEFAULT_EXPORT_BINDING then
          T := Returning(ReturnType).CompileFunction('default', Parameters, Body, False, False, False, False, IsGenerator, IsAsync)
        else T := Returning(ReturnType).CompileFunction(D.LocalName, Parameters, Body, False, False, False, False, IsGenerator, IsAsync);
        T^.SourceRange := SourceRange;
      end;
      EmitClosure(R, T);
    end
    else Emit(Ins(opLoadHole, R, 0, 0));
  end;
  for I := 0 to ModPublish.Count - 1 do
  begin
    if not ResolveLocal(FS, ModPublish[I], R) then
      RaiseUndefinedExportError(CurProg, ModPublish[I]);
    { the cell reaches other modules and namespaces before the declaration runs: its entry stores the hole. An
      export const's cell is marked immutable, for its importers' caches }
    InTDZ(ModPublish[I]);
    if ModImportNames.Count + I >= MODCELL_CONST then
      raise ECompileError.Create('Too many module bindings: more than 8388608');
    if BindingIsConst(ModPublish[I]) then Emit(Ins(opMakeModCell, R, TR, (ModImportNames.Count + I) or MODCELL_CONST))
    else Emit(Ins(opMakeModCell, R, TR, ModImportNames.Count + I));
  end;
end;

type
  { 16.2.1.? top-level await: an await (or for await, await using) outside every function }
  TTLAScan = class(TGocciaASTChildVisitor)
  public
    Found: Boolean;
    procedure VisitChild(const ANode: TGocciaASTNode); override;
    procedure EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
      const AFlags: TGocciaASTPartFlags); override;
    procedure LeavePart; override;
  end;

procedure TTLAScan.EnterPart(const AKind: TGocciaASTPartKind; const AStartOffset, AEndOffset: Integer;
  const AFlags: TGocciaASTPartFlags);
begin
end;

procedure TTLAScan.LeavePart;
begin
end;

procedure TTLAScan.VisitChild(const ANode: TGocciaASTNode);
var Def: TGocciaClassDefinition; I, J: Integer;
begin
  if (ANode = nil) or Found then Exit;
  CountStep;
  { 15.7.14 ClassDefinitionEvaluation: a class's heritage, decorators and computed keys are evaluated in the
    enclosing context, so an await there is the module's own; its bodies, initializers and static blocks are
    functions of their own }
  if (ANode is TGocciaClassExpression) or (ANode is TGocciaClassDeclaration) then
  begin
    if ANode is TGocciaClassExpression then Def := TGocciaClassExpression(ANode).ClassDefinition
    else Def := TGocciaClassDeclaration(ANode).ClassDefinition;
    if Def = nil then Exit;
    for I := 0 to High(Def.Decorators) do VisitChild(Def.Decorators[I]);
    VisitChild(Def.SuperClassExpression);
    for I := 0 to High(Def.FElements) do
    begin
      for J := 0 to High(Def.FElements[I].Decorators) do VisitChild(Def.FElements[I].Decorators[J]);
      if Def.FElements[I].IsComputed then VisitChild(Def.FElements[I].ComputedKeyExpression);
    end;
    Exit;
  end;
  if (ANode is TGocciaFunctionExpression) or (ANode is TGocciaArrowFunctionExpression) or
     (ANode is TGocciaFunctionDeclaration) or (ANode is TGocciaObjectMethodDefinition) or
     (ANode is TGocciaGetterExpression) or (ANode is TGocciaSetterExpression) then Exit;
  { a for (await using x of ...) head disposes each value with an await (14.7.5.7 ForIn/OfBodyEvaluation) }
  if (ANode is TGocciaAwaitExpression) or (ANode is TGocciaForAwaitOfStatement) or
     ((ANode is TGocciaUsingDeclaration) and TGocciaUsingDeclaration(ANode).IsAwait) or
     ((ANode is TGocciaForOfStatement) and TGocciaForOfStatement(ANode).IsAwaitUsing) then
  begin
    Found := True;
    Exit;
  end;
  ANode.ForEachChild(Self);
end;

procedure PatternNames(P: TGocciaDestructuringPattern; L: TStringList);
var I, Steps: Integer;
begin
  Steps := COMPILE_LIMIT_STEPS;
  if P is TGocciaIdentifierDestructuringPattern then L.AddObject(TGocciaIdentifierDestructuringPattern(P).Name, P)
  else if P is TGocciaAssignmentDestructuringPattern then PatternNames(TGocciaAssignmentDestructuringPattern(P).Left, L)
  else if P is TGocciaRestDestructuringPattern then PatternNames(TGocciaRestDestructuringPattern(P).Argument, L)
  else if P is TGocciaArrayDestructuringPattern then
  begin
    for I := 0 to TGocciaArrayDestructuringPattern(P).Elements.Count - 1 do
    begin
      Dec(Steps);
      if Steps <= 0 then CheckCompileLimits(Steps);
      if Assigned(TGocciaArrayDestructuringPattern(P).Elements[I]) then
        PatternNames(TGocciaArrayDestructuringPattern(P).Elements[I], L);
    end;
  end
  else if P is TGocciaObjectDestructuringPattern then
    for I := 0 to TGocciaObjectDestructuringPattern(P).Properties.Count - 1 do
    begin
      Dec(Steps);
      if Steps <= 0 then CheckCompileLimits(Steps);
      PatternNames(TGocciaObjectDestructuringPattern(P).Properties[I].Pattern, L);
    end;
end;

{ 16.2.1.7.1 ParseModule's entries, from the top level; Nodes gets the statements to compile (export wrappers
  unwrapped, imports and export lists dropped) }
function ModuleRequestKey(const Spec, AType: UnicodeString): UnicodeString;
begin
  Result := UnicodeString(IntToStr(Length(AType))) + #1 + AType + Spec;
end;

function ModuleRequestParts(const Key: UnicodeString; out Spec, AType: UnicodeString): Boolean;
var I, N: Integer;
begin
  Spec := '';
  AType := '';
  Result := False;
  { the digits of the type's length, without a leading zero but for 0 itself, then #1 }
  I := 1;
  N := 0;
  while (I <= Length(Key)) and (Key[I] >= '0') and (Key[I] <= '9') do
  begin
    if (I > 1) and (N = 0) then Exit;
    if N > (Length(Key) - Ord(Key[I]) + Ord('0')) div 10 then Exit;
    N := N * 10 + Ord(Key[I]) - Ord('0');
    Inc(I);
  end;
  if (I = 1) or (I > Length(Key)) or (Key[I] <> #1) or (N > Length(Key) - I) then Exit;
  AType := Copy(Key, I + 1, N);
  Spec := Copy(Key, I + 1 + N, MaxInt);
  Result := True;
end;

function RequestSpecifier(const Key: UnicodeString): UnicodeString;
var AType: UnicodeString;
begin
  if not ModuleRequestParts(Key, Result, AType) then Result := Key;
end;

procedure CollectModule(Prog: TGocciaProgram; MI: TModuleInfo; Nodes: TList<TGocciaASTNode>; C: TCompiler);
var I, J, K, DeclLine, DeclColumn: Integer;
  N: TGocciaASTNode; Names, ExpNames, ExpLocals: TStringList; Pair: TStringStringMap.TKeyValuePair;
  E: TModEntry; Scan: TTLAScan; ReqKey: UnicodeString;
  ExpIndex, PublishIndex: TNameIndex; Probes: Integer;
  ImportCount, IndirectCount, LocalCount, StarCount: Integer;
  { AddImport, AddExport and AddIndirect run once for each name, one statement's names included: each looks at the
    run's limits first (CheckCompileLimitsNow), so one statement of many names stops within one name of its
    deadline }
  procedure AddImport(const Local, Req, Imported: UnicodeString; Decl: TGocciaImportDeclaration);
  begin
    CheckCompileLimitsNow;
    if C.ModImportIndexOf(AnsiString(Local)) >= 0 then
      RaiseNameEarlyError('Identifier ''' + Local + ''' has already been declared', Local, Decl);
    { module code is strict: eval and arguments are no BindingIdentifiers }
    if (Local = 'eval') or (Local = 'arguments') then
      RaiseNameEarlyError('Unexpected eval or arguments in strict mode', Local, Decl);
    C.ModImportNames.Add(Local);
    if ImportCount >= Length(MI.Imports) then
      SetLength(MI.Imports, ImportCount * 2 + 8);
    with MI.Imports[ImportCount] do
    begin
      LocalName := Local; Request := Req; ImportName := Imported; ExportName := ''; Slot := C.ModImportNames.Count - 1;
      SourceLine := DeclLine; SourceColumn := DeclColumn;
    end;
    Inc(ImportCount);
  end;
  procedure AddExport(const Exp, Local: UnicodeString; Node: TGocciaASTNode);
  var P: Integer; Found: Boolean;
  begin
    CheckCompileLimitsNow;
    Found := ExpIndex.IndexOf(AnsiString(Exp), P) >= 0;
    C.CountModuleName(P);
    if Found then RaiseNameEarlyError('Duplicate export of ''' + Exp + '''', Exp, Node);
    ExpNames.Add(Exp);
    ExpLocals.Add(Local);
  end;
  procedure AddExportPattern(P: TGocciaDestructuringPattern);
  var M: Integer;
  begin
    if Names = nil then
    begin
      Names := TStringList.Create;
      Names.UseLocale := False;
      Names.CaseSensitive := True;
    end
    else Names.Clear;
    PatternNames(P, Names);
    for M := 0 to Names.Count - 1 do AddExport(Names[M], Names[M], TGocciaASTNode(Names.Objects[M]));
  end;
  { Exp is exported already as the declaration of its own name a namespace merges with (an exported namespace,
    function, class or enum); an export list's or a default's export of it is a duplicate AddExport reports }
  function ExportedAlready(const Exp: UnicodeString): Boolean;
  var P, Probes: Integer;
  begin
    P := ExpIndex.IndexOf(AnsiString(Exp), Probes);
    Result := (P >= 0) and (ExpLocals[P] = Exp);
  end;
  procedure AddIndirect(const Exp, Req, Imported: UnicodeString; Decl: TGocciaReExportDeclaration);
  var P: Integer; Found: Boolean;
  begin
    CheckCompileLimitsNow;
    Found := ExpIndex.IndexOf(AnsiString(Exp), P) >= 0;
    C.CountModuleName(P);
    if Found then RaiseNameEarlyError('Duplicate export of ''' + Exp + '''', Exp, Decl);
    ExpNames.Add(Exp);
    ExpLocals.Add(#0);   { not a local }
    if IndirectCount >= Length(MI.IndirectExports) then
      SetLength(MI.IndirectExports, IndirectCount * 2 + 8);
    with MI.IndirectExports[IndirectCount] do
    begin
      ExportName := Exp; Request := Req; ImportName := Imported; LocalName := ''; Slot := -1;
      SourceLine := DeclLine; SourceColumn := DeclColumn;
    end;
    Inc(IndirectCount);
  end;
begin
  Names := nil;
  ExpNames := TStringList.Create; ExpLocals := TStringList.Create;
  ExpNames.UseLocale := False; ExpLocals.UseLocale := False;
  ExpNames.CaseSensitive := True; ExpLocals.CaseSensitive := True;
  ExpIndex := TNameIndex.Create(ExpNames);
  PublishIndex := TNameIndex.Create(C.ModPublish);
  ImportCount := 0; IndirectCount := 0; LocalCount := 0; StarCount := 0;
  if Nodes.Capacity < Prog.Body.Count then Nodes.Capacity := Prog.Body.Count;
  try
    for I := 0 to Prog.Body.Count - 1 do
    begin
      C.CountStep;
      N := Prog.Body[I];
      case KindOf(ModuleDeclKinds, ModuleDeclClasses, N) of
        0: begin
             { MI.AddRequest reads a list as long as the source: a look at the limits for each import }
             CheckCompileLimitsNow;
             DeclLine := N.Line; DeclColumn := N.Column;
             if (I < Length(C.DeclarationLocations)) and (C.DeclarationLocations[I].Line > 0) then
             begin
               DeclLine := C.DeclarationLocations[I].Line;
               DeclColumn := C.DeclarationLocations[I].Column;
             end;
             with TGocciaImportDeclaration(N) do
             begin
               if DuplicateBinding <> '' then
                 RaiseOffsetEarlyError('Identifier ''' + DuplicateBinding + ''' has already been declared',
                   Span.Coordinates, SpecifierOffset(DuplicateBinding, 2), N);
               ReqKey := ModuleRequestKey(ModulePath, AttributeType);
               MI.AddRequest(ReqKey, DeclLine, DeclColumn);
               if Phase = icpSource then
               begin
                 { the source phase loads the module, never evaluates it }
                 for Pair in Imports do AddImport(Pair.Key, ReqKey, ModSource, TGocciaImportDeclaration(N));
                 Continue;
               end;
               if Phase = icpDefer then
               begin
                 MI.AddDeferred(ReqKey);
                 AddImport(NamespaceName, ReqKey, ModDeferNamespace, TGocciaImportDeclaration(N));
               end
               else
               begin
                 MI.AddEager(ReqKey);
                 if NamespaceName <> '' then AddImport(NamespaceName, ReqKey, ModNamespace, TGocciaImportDeclaration(N));
               end;
               for Pair in Imports do AddImport(Pair.Key, ReqKey, Pair.Value, TGocciaImportDeclaration(N));
             end;
           end;
        1: begin
             { MI.AddRequest reads a list as long as the source: a look at the limits for each re-export }
             CheckCompileLimitsNow;
             DeclLine := N.Line; DeclColumn := N.Column;
             if (I < Length(C.DeclarationLocations)) and (C.DeclarationLocations[I].Line > 0) then
             begin
               DeclLine := C.DeclarationLocations[I].Line;
               DeclColumn := C.DeclarationLocations[I].Column;
             end;
             with TGocciaReExportDeclaration(N) do
             begin
               ReqKey := ModuleRequestKey(ModulePath, AttributeType);
               MI.AddRequest(ReqKey, DeclLine, DeclColumn);
               MI.AddEager(ReqKey);
               if IsStarExport and not HasNamespaceName then
               begin
                 if StarCount >= Length(MI.StarExports) then
                   SetLength(MI.StarExports, StarCount * 2 + 4);
                 MI.StarExports[StarCount] := ReqKey;
                 Inc(StarCount);
               end
               else if IsStarExport then AddIndirect(NamespaceName, ReqKey, ModNamespace, TGocciaReExportDeclaration(N))
               else for Pair in ExportsTable do AddIndirect(Pair.Key, ReqKey, Pair.Value, TGocciaReExportDeclaration(N));
             end;
           end;
        2: for Pair in TGocciaExportDeclaration(N).ExportsTable do AddExport(Pair.Key, Pair.Value, N);
        3: begin
             with TGocciaExportVariableDeclaration(N).Declaration do
               for J := 0 to High(Variables) do
                 if Variables[J].IsPattern then AddExportPattern(Variables[J].Pattern)
                 else AddExport(Variables[J].Name, Variables[J].Name, TGocciaExportVariableDeclaration(N).Declaration);
             Nodes.Add(TGocciaExportVariableDeclaration(N).Declaration);
           end;
        4: begin
             AddExportPattern(TGocciaExportDestructuringDeclaration(N).Declaration.Pattern);
             Nodes.Add(TGocciaExportDestructuringDeclaration(N).Declaration);
           end;
        5: begin
             AddExport(TGocciaExportFunctionDeclaration(N).Declaration.Name,
               TGocciaExportFunctionDeclaration(N).Declaration.Name,
               TGocciaExportFunctionDeclaration(N).Declaration);
             Nodes.Add(TGocciaExportFunctionDeclaration(N).Declaration);
           end;
        6: begin
             AddExport(TGocciaExportClassDeclaration(N).Declaration.ClassDefinition.Name,
               TGocciaExportClassDeclaration(N).Declaration.ClassDefinition.Name,
               TGocciaExportClassDeclaration(N).Declaration);
             Nodes.Add(TGocciaExportClassDeclaration(N).Declaration);
           end;
        7: begin
             AddExport(TGocciaExportEnumDeclaration(N).Declaration.Name,
               TGocciaExportEnumDeclaration(N).Declaration.Name,
               TGocciaExportEnumDeclaration(N).Declaration);
             Nodes.Add(TGocciaExportEnumDeclaration(N).Declaration);
           end;
        8: begin
             { exported once: a later namespace of the name, or one after the exported function, class or enum it
               merges with, adds to the same binding }
             with TGocciaExportNamespaceDeclaration(N) do
               if Declaration.IsInstantiated and not ExportedAlready(Declaration.Name) then
                 AddExport(Declaration.Name, Declaration.Name, Declaration);
             Nodes.Add(TGocciaExportNamespaceDeclaration(N).Declaration);
           end;
        9: begin
             if Assigned(C.ModDefault) then RaiseEarlyError('Duplicate export of ''default''', N);
             C.ModDefault := TGocciaExportDefaultDeclaration(N);
             AddExport('default', TGocciaExportDefaultDeclaration(N).LocalName, N);
             Nodes.Add(N);
           end;
      else
        Nodes.Add(N);
      end;
    end;
    SetLength(MI.Imports, ImportCount);
    SetLength(MI.StarExports, StarCount);
    { 16.2.1.7.1 step 10: a local export of an imported binding becomes an indirect export; a namespace import's
      resolves to the imported module's namespace (two of them through export * are the same binding) }
    for I := 0 to ExpNames.Count - 1 do
    begin
      CheckCompileLimitsNow;   { one look for each name, as AddExport's: the list has no cap }
      if ExpLocals[I] = #0 then Continue;
      K := C.ModImportIndexOf(ExpLocals[I]);
      if K >= 0 then
      begin
        if IndirectCount >= Length(MI.IndirectExports) then
          SetLength(MI.IndirectExports, IndirectCount * 2 + 8);
        with MI.IndirectExports[IndirectCount] do
        begin
          ExportName := ExpNames[I]; Request := MI.Imports[K].Request; ImportName := MI.Imports[K].ImportName;
          LocalName := ''; Slot := -1;
          SourceLine := MI.Imports[K].SourceLine; SourceColumn := MI.Imports[K].SourceColumn;
        end;
        Inc(IndirectCount);
        Continue;
      end;
      E := Default(TModEntry);
      E.ExportName := ExpNames[I]; E.LocalName := ExpLocals[I];
      J := PublishIndex.IndexOf(ExpLocals[I], Probes);
      C.CountModuleName(Probes);
      if J < 0 then J := C.ModPublish.Add(ExpLocals[I]);
      E.Slot := -1 - J;   { fixed below, once the import count is known }
      if LocalCount >= Length(MI.LocalExports) then
        SetLength(MI.LocalExports, LocalCount * 2 + 8);
      MI.LocalExports[LocalCount] := E;
      Inc(LocalCount);
    end;
    SetLength(MI.IndirectExports, IndirectCount);
    SetLength(MI.LocalExports, LocalCount);
    for I := 0 to LocalCount - 1 do
    begin
      C.CountStep;
      if MI.LocalExports[I].Slot < 0 then MI.LocalExports[I].Slot := C.ModImportNames.Count - 1 - MI.LocalExports[I].Slot;
    end;
    MI.SlotCount := C.ModImportNames.Count + C.ModPublish.Count;
    { The parser refuses a nested import or export declaration (RefuseNestedModuleDeclaration). It also notes every
      await outside all functions, those in code it then drops included (a loop skipped with a warning, an abstract
      member), so a module it noted one in is looked through once more; most modules have none. }
    MI.HasTLA := Prog.HasTopLevelAwait;
    if MI.HasTLA then
    begin
      Scan := TTLAScan.Create;
      try
        I := 0;
        while (I < Nodes.Count) and not Scan.Found do
        begin
          Scan.VisitChild(Nodes[I]);
          Inc(I);
        end;
        MI.HasTLA := Scan.Found;
      finally
        Scan.Free;
      end;
    end;
  finally
    ExpIndex.Free; PublishIndex.Free;
    Names.Free; ExpNames.Free; ExpLocals.Free;
  end;
end;

function CompileLazyFunctionIn(const Params: TGocciaParameterArray; Body: TGocciaASTNode; Stub: Pointer;
  const SourceName: UnicodeString): PFuncTemplate;
var C: TCompiler; Outer: TFuncState; OT: PFuncTemplate; St: PLazyStub; I: Integer;
begin
  St := PLazyStub(Stub);
  C := TCompiler.Create;
  C.StackFloor := NativeStackWalkLimit;
  { no CovSourceMap: a lazy function is never compiled under coverage (LazyOn), and a lazy source is read by the
    unrestricted profile, which runs no JSX transform }
  Outer := TFuncState.Create;
  New(OT);
  FillChar(OT^, SizeOf(TFuncTemplate), 0);
  try
    C.SourceName := SourceName;
    C.Goal := 1;
    if St^.Src.IsModule then
    begin
      C.Goal := 3;
      C.ModImportNames := TStringList.Create;
      C.ModImportNames.UseLocale := False;
      C.ModImportNames.CaseSensitive := True;
      for I := 0 to High(St^.Src.ModImports) do C.ModImportNames.Add(St^.Src.ModImports[I]);
    end
    else if St^.Src.HaveImports then
    begin
      { a function of eval code at a module's top level: the module's imports, as the eval code saw them }
      C.EvalModImports := True;
      C.ModImportNames := TStringList.Create;
      C.ModImportNames.UseLocale := False;
      C.ModImportNames.CaseSensitive := True;
      for I := 0 to High(St^.Src.ModImports) do C.ModImportNames.Add(St^.Src.ModImports[I]);
    end;
    OT^.IsStrict := St^.IsStrict;
    { an arrow's this in a derived constructor: checked until super() (InDerivedCtor) }
    OT^.IsClassCtor := St^.InDerivedCtor;
    OT^.IsDerived := St^.InDerivedCtor;
    Outer.Tpl := OT;
    Outer.IsLazyOuter := True;
    Outer.ArgsReg := -1; Outer.HomeReg := -1; Outer.NewTargetReg := -1; Outer.CtorReg := -1; Outer.UsingCapReg := -1;
    C.FS := Outer;
    C.PushScope(True);
    for I := 0 to High(St^.Names) do
    begin
      Outer.Scopes[0].Add(St^.Names[I], I, (St^.Flags[I] and efConst) <> 0);
      with Outer.Scopes[0].Bindings[Outer.Scopes[0].Count - 1] do
      begin
        IsLexical := (St^.Flags[I] and efLexical) <> 0;
        Initialized := not IsLexical;
        IsFnName := (St^.Flags[I] and efFnName) <> 0;
        HoleNop := -1;
      end;
    end;
    Outer.FreeReg := Length(St^.Names);
    C.PresetUpvals := Copy(St^.Names);
    C.PendingStrict := Ord(St^.IsStrict);
    C.ObjLiteralMethod := St^.ObjLiteralMethod;
    C.PendingNoArguments := St^.NoArguments;
    C.PendingStaticBlock := St^.StaticBlock;
    Result := C.CompileFunction(St^.CompileName, Params, Body, St^.IsArrow, St^.IsMethod, St^.IsClassCtor,
      St^.IsDerived, St^.IsGenerator, St^.IsAsync);
  finally
    while Outer.ScopeCount > 0 do
    begin
      Dec(Outer.ScopeCount);
      Outer.Scopes[Outer.ScopeCount].Free;
    end;
    Outer.Free;
    Dispose(OT);
    C.ModImportNames.Free;
    C.Free;
  end;
end;

{ maps every instruction and function-declaration position in a compiled template tree from preprocessor-generated
  coordinates back to the original source file. Called once at the end of CompileProgram only when a preprocessor
  rewrote the source (SourceMap <> nil), so non-JSX files pay no compile-time cost and emit identical bytecode. }
procedure TranslateTemplatePositions(T: PFuncTemplate; Map: TGocciaSourceMap);
var I, L, C, LastL, LastC, OrigL, OrigC: Integer;
begin
  if T = nil then Exit;
  if (T^.DeclLine > 0) and Map.Translate(T^.DeclLine, T^.DeclCol, OrigL, OrigC) then
  begin
    T^.DeclLine := OrigL;
    T^.DeclCol := OrigC;
  end;
  LastL := -1;
  LastC := -1;
  OrigL := 0;
  OrigC := 0;
  for I := 0 to T^.CodeLen - 1 do
  begin
    if I > High(T^.Lines) then Break;
    L := T^.Lines[I];
    if L <= 0 then Continue;
    if I <= High(T^.Cols) then C := T^.Cols[I] else C := 0;
    if (L <> LastL) or (C <> LastC) then
    begin
      LastL := L;
      LastC := C;
      if not Map.Translate(L, C, OrigL, OrigC) then
      begin
        OrigL := L;
        OrigC := C;
      end;
    end;
    T^.Lines[I] := OrigL;
    if I <= High(T^.Cols) then T^.Cols[I] := OrigC;
  end;
  for I := 0 to High(T^.Children) do
    TranslateTemplatePositions(T^.Children[I], Map);
end;

{ CompileProgram's one compile; Checking: see TCompiler.Checking }
function CompileOnce(Prog: TGocciaProgram; const SourceName: UnicodeString; ReturnLast: Boolean;
  Goal: Integer; const DeclarationLocations: TModuleDeclarationLocations;
  const ProfileSourceName: UnicodeString; SourceMap: TGocciaSourceMap; Checking: Boolean): PFuncTemplate;
var C: TCompiler; Params: TGocciaParameterArray; I: Integer; Nodes: TList<TGocciaASTNode>; Strict: Boolean;
  MI: TModuleInfo; Outer: TFuncState; OT: PFuncTemplate; Desc, Entry: UnicodeString; Fields: TUnicodeStringArray;
  K, P1, D, Ser: Integer; Done: Boolean;
begin
  C := TCompiler.Create;
  C.StackFloor := NativeStackWalkLimit;
  C.CurProg := Prog;
  C.Checking := Checking;
  C.SourceName := SourceName;
  C.CovSourceMap := SourceMap;
  if ProfileSourceName <> '' then C.ProfName := ProfileSourceName else C.ProfName := SourceName;
  C.DeclarationLocations := DeclarationLocations;
  C.FS := nil;
  C.ProfLine := -1;
  { the compile profile (--profile=compile), unless the source is the host's }
  if not Checking then C.Prof := TGocciaCompileProfiler.Instance;
  if (C.Prof <> nil) and C.Prof.IsExcluded(C.ProfName) then C.Prof := nil;
  if C.Prof <> nil then
  begin
    C.ProfPositions := TDictionary<PFuncTemplate, Int64>.Create;
    C.Prof.BeginCompile;
  end;
  Done := False;
  Result := nil;
  C.ReturnLast := ReturnLast;
  { goal 0 included: a direct eval's from strict code, whose own direct evals are strict code too }
  Strict := HasUseStrictDirective(Prog) or not ProfileNonStrict;
  C.PendingStrict := Ord(Strict);
  if Strict and (Goal = 2) then Goal := 0;   { strict eval code: its declarations stay its own }
  C.Goal := Goal;
  C.IsEvalCode := SourceName = '<eval>';
  C.EvalContext := (SourceName = '<eval>') or (SourceName = '<shadow-realm-eval>');
  Nodes := TList<TGocciaASTNode>.Create;
  SetLength(Params, 0);
  MI := nil;
  if (C.Prof <> nil) and (SourceMap <> nil) then C.Prof.PushSourceMap(C.ProfName, SourceMap);
  try
    if C.CovOn then
    begin
      if Prog.CoverageHints.IgnoreFile then TGocciaCoverageTracker.Instance.ExcludeFile(SourceName);
      if Length(Prog.CoverageHints.Items) > 0 then C.CovIgnored := TGocciaCoverageIgnoredCode.Create(Prog);
    end;
    { 16.1.1 / 19.2.1.1: import and export declarations belong to modules only }
    if Goal <> 3 then
      for I := 0 to Prog.Body.Count - 1 do
        if KindOf(ModuleDeclKinds, ModuleDeclClasses, Prog.Body[I]) < Length(ModuleDeclClasses) then
          if C.EvalContext then RaiseEarlyError('Module declarations are not allowed in eval code', Prog.Body[I])
          else RaiseEarlyError('Cannot use import or export outside a module', Prog.Body[I]);
    if Goal = 3 then
    begin
      { 16.2.1.7.1 ParseModule: strict, the imports and exports collected, a generator whose start is the module's
        instantiation (InitializeEnvironment) and whose resumption its evaluation }
      C.PendingStrict := 1;
      C.ModImportNames := TStringList.Create; C.ModImportNames.UseLocale := False; C.ModImportNames.CaseSensitive := True;
      C.ModPublish := TStringList.Create; C.ModPublish.UseLocale := False; C.ModPublish.CaseSensitive := True;
      MI := TModuleInfo.Create;
      { collecting the declarations is the module's own compile work: the profile charges its time and its name
        lookups to the module's record, the one CompileFunction enters for the module's code }
      if C.Prof <> nil then C.Prof.EnterTemplate('', -1, '<module>', C.ProfName, 0, 0);
      CollectModule(Prog, MI, Nodes, C);
      SetLength(Params, 1);
      FillChar(Params[0], SizeOf(Params[0]), 0);
      Params[0].Name := '%modcells';
      Result := C.CompileFunction('<module>', Params, nil, False, False, False, False, True, MI.HasTLA, nil, Nodes);
      LastModuleInfo := MI;
      MI := nil;
    end
    else if Goal = 4 then
    begin
      { a direct eval in function code: an arrow (this, arguments, new.target its caller's) inside a stand-in for
        the caller whose bindings are the call site's, by index into the description (the eval's upvalues) }
      Outer := TFuncState.Create;
      New(OT);
      FillChar(OT^, SizeOf(TFuncTemplate), 0);
      Outer.Tpl := OT;
      Outer.IsEvalOuter := True;
      Outer.ArgsReg := -1; Outer.HomeReg := -1; Outer.NewTargetReg := -1; Outer.CtorReg := -1; Outer.UsingCapReg := -1;
      C.FS := Outer;
      C.PushScope(True);
      Desc := EvalOuterDesc;
      K := 0;
      while Desc <> '' do
      begin
        P1 := Pos(#1, Desc);
        Entry := Copy(Desc, 1, P1 - 1);
        Delete(Desc, 1, P1);
        Fields := Entry.Split([#2]);
        if Fields[0] = '%noargs' then Outer.NoArguments := True;
        if Fields[0] = '%nonewtarget' then Outer.NoNewTarget := True;
        if Fields[0] = '%derivedthis' then Outer.DerivedThis := True;
        if Fields[0] = '%globalvar' then Outer.GlobalVarEnv := True;
        if Copy(Fields[0], 1, 11) = '%modimport ' then
        begin
          { the module's import of local name N at slot S ('%modimport S N') }
          Ser := Pos(' ', Copy(Fields[0], 12, MaxInt));
          if (Ser > 0) and TryStrToInt(Copy(Fields[0], 12, Ser - 1), P1) then
          begin
            if C.ModImportNames = nil then
            begin
              C.ModImportNames := TStringList.Create;
              C.ModImportNames.UseLocale := False;
              C.ModImportNames.CaseSensitive := True;
            end;
            while C.ModImportNames.Count <= P1 do C.ModImportNames.Add('');
            C.ModImportNames[P1] := Copy(Fields[0], 12 + Ser, MaxInt);
            if C.ModImportIndex <> nil then C.ModImportIndex.Reset;   { a name set in place }
            C.EvalModImports := True;
          end;
        end;
        { this code's own hidden with and eval environment names come after the caller's }
        if (Copy(Fields[0], 1, 8) = '%evalenv') and TryStrToInt(Copy(Fields[0], 9, 20), Ser) and (Ser >= C.WithSerial) then
          C.WithSerial := Ser + 1;
        if (Copy(Fields[0], 1, 9) = '%evalenvb') and TryStrToInt(Copy(Fields[0], 10, 20), Ser) and (Ser >= C.WithSerial) then
          C.WithSerial := Ser + 1;
        if (Copy(Fields[0], 1, 5) = '%with') and TryStrToInt(Copy(Fields[0], 6, 20), Ser) and (Ser >= C.WithSerial) then
          C.WithSerial := Ser + 1;
        Outer.Scopes[0].Add(Fields[0], K, (StrToInt(Fields[3]) and efConst) <> 0);
        with Outer.Scopes[0].Bindings[Outer.Scopes[0].Count - 1] do
        begin
          IsLexical := (StrToInt(Fields[3]) and efLexical) <> 0;
          Initialized := (StrToInt(Fields[3]) and efInitialized) <> 0;
          IsFnName := (StrToInt(Fields[3]) and efFnName) <> 0;
          HoleNop := -1;
        end;
        SetLength(C.EvalFlags, K + 1);
        C.EvalFlags[K] := StrToInt(Fields[3]);
        SetLength(C.EvalDepth, K + 1);
        if Length(Fields) > 4 then C.EvalDepth[K] := StrToInt(Fields[4]) else C.EvalDepth[K] := 0;
        Inc(K);
      end;
      Outer.FreeReg := K;
      { the eval variable environments of the caller and the functions around it, outermost first: each holds
        the names no binding of its function (or one inside it) does }
      for D := 64 downto 0 do
      begin
        { (a function's body environment and its parameters' at the same depth: the body's, listed first, is asked
          first and is the caller's variable environment) }
        for I := Outer.Scopes[0].Count - 1 downto 0 do
          if (Copy(Outer.Scopes[0].Bindings[I].Name, 1, 8) = '%evalenv') and (C.EvalDepth[Outer.Scopes[0].Bindings[I].Reg] = D) then
          begin
            C.PushWithEntry(Outer.Scopes[0].Bindings[I].Name, Outer, 0, 2, D);
            if D = 0 then C.EvalVarEnv := Outer.Scopes[0].Bindings[I].Name;
          end;
        { the with statements around the call, outermost first (the bindings come innermost first): kind 3,
          Scope the object's position }
        for I := Outer.Scopes[0].Count - 1 downto 0 do
          if (Copy(Outer.Scopes[0].Bindings[I].Name, 1, 5) = '%with') and (C.EvalDepth[Outer.Scopes[0].Bindings[I].Reg] = D) then
            C.PushWithEntry(Outer.Scopes[0].Bindings[I].Name, Outer, I, 3, D);
      end;
      Nodes.Capacity := Prog.Body.Count;
      for I := 0 to Prog.Body.Count - 1 do Nodes.Add(Prog.Body[I]);
      try
        Result := C.CompileFunction('<eval>', Params, nil, True, False, False, False, False, False, nil, Nodes);
      finally
        C.FS := nil;
        Outer.Scopes[0].Free;
        Outer.Free;
        Dispose(OT);
      end;
    end
    else
    begin
      Nodes.Capacity := Prog.Body.Count;
      for I := 0 to Prog.Body.Count - 1 do Nodes.Add(Prog.Body[I]);
      Result := C.CompileFunction('<script>', Params, nil, False, False, False, False, False, False, nil, Nodes);
    end;
    if SourceMap <> nil then TranslateTemplatePositions(Result, SourceMap);
    if not Checking and (Goal <> 3) and (Goal <> 4) and (GetEnvironmentVariable('GOCCIA_DUMP') <> '') then
      DumpTemplates(Result, LocaleEnvironmentVariable('GOCCIA_DUMP'));
    Done := True;
  finally
    if C.Prof <> nil then
    begin
      { the functions' final names (a binding names a function after its body compiled); the names' positions are
        read through the map }
      try
        if Done then
        begin
          C.Prof.EndCompile('<module>', Result^.CodeLen);
          C.ProfNameAll(Result);
        end
        else
          C.Prof.EndCompile('', -1);
      finally
        if SourceMap <> nil then C.Prof.PopSourceMap;
      end;
      C.ProfPositions.Free;
    end;
    MI.Free;
    C.ModImportNames.Free;
    C.ModPublish.Free;
    C.CovIgnored.Free;
    Nodes.Free;
    C.Free;
  end;
end;

{ The early errors of the code that Prog holds and never runs (TGocciaProgram.HoldsUnrunCode). The program is compiled
  with that code in it, so that the error raised is the one the code gives where it runs, and the result is dropped: the
  compile that is kept has no trace of it. A limit of the bytecode, the native stack or the memory that this
  compile meets is no error, as the program without that code may be within it; what comes after it is not looked at. }
procedure CheckUnrunCode(Prog: TGocciaProgram; const SourceName: UnicodeString; ReturnLast: Boolean;
  Goal: Integer; const DeclarationLocations: TModuleDeclarationLocations; SourceMap: TGocciaSourceMap);
var Mark, SavedSites: Integer; SavedPrefix, SavedAnonymous: Boolean;
begin
  Mark := TemplateMark;
  SavedSites := TemplateSiteNext;
  SavedPrefix := EvalStrictPrefix;
  SavedAnonymous := DynFuncAnonymous;
  try
    try
      CompileOnce(Prog, SourceName, ReturnLast, Goal, DeclarationLocations, '', SourceMap, True);
    except
      on E: ECompileError do
        if (E is EEarlySyntaxError) and not (E is ELimitSyntaxError) then raise;
      on EHeapExternalMemoryLimit do;
    end;
  finally
    FreeAndNil(LastModuleInfo);
    FreeTemplatesFrom(Mark);
    TemplateSiteNext := SavedSites;
    EvalStrictPrefix := SavedPrefix;
    DynFuncAnonymous := SavedAnonymous;
  end;
end;

{ A compile that fails gives back every template it registered (#3005): no function, closure or frame refers to
  them, and without this they stayed until the engine ended, a lazy function's at each call. An engine fault ends
  the engine, which frees them then. }
function CompileProgram(Prog: TGocciaProgram; const SourceName: UnicodeString; ReturnLast: Boolean;
  Goal: Integer; const DeclarationLocations: TModuleDeclarationLocations;
  const ProfileSourceName: UnicodeString; SourceMap: TGocciaSourceMap): PFuncTemplate;
var Mark: Integer;
begin
  Mark := TemplateMark;
  try
    if Prog.HoldsUnrunCode then
      CheckUnrunCode(Prog, SourceName, ReturnLast, Goal, DeclarationLocations, SourceMap);
    Result := CompileOnce(Prog, SourceName, ReturnLast, Goal, DeclarationLocations, ProfileSourceName, SourceMap,
      False);
  except
    on E: Exception do
    begin
      if not IsEngineFault(E) then FreeTemplatesFrom(Mark);
      raise;
    end;
  end;
end;

function CompileLazyFunction(const Params: TGocciaParameterArray; Body: TGocciaASTNode; Stub: Pointer;
  const SourceName: UnicodeString): PFuncTemplate;
var Mark: Integer;
begin
  Mark := TemplateMark;
  try
    Result := CompileLazyFunctionIn(Params, Body, Stub, SourceName);
  except
    on E: Exception do
    begin
      if not IsEngineFault(E) then FreeTemplatesFrom(Mark);
      raise;
    end;
  end;
end;

{ the managed threadvars of this unit, released when the thread ends (Goccia.ThreadCleanupRegistry): FPC does not
  finalize a threadvar, and every engine thread leaves its strings, arrays and objects behind otherwise }
procedure GocciaCompilerThreadvarCleanup;
begin
  EvalOuterDesc := '';
end;

initialization
  {$I Goccia.Compiler.ThreadState.inc}
  RegisterThreadvarCleanup(@GocciaCompilerThreadvarCleanup);
end.
