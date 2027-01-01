unit Goccia.Coverage.IgnoredCode;

{$I Goccia.inc}

{ What a program's `istanbul ignore` comments leave out of the coverage, as
  Istanbul's instrumenter decides it (istanbul-lib-instrument's visitor.js, on
  a tree from Babel's parser):

  - Babel gives a comment to the outermost node that starts right after it. A
    node in parentheses starts inside them, so a comment before its `(` is
    its own too, unless an outer node starts there.
  - `next` leaves the node out with all it holds, if the instrumenter visits
    nodes of that type. Calls, for one, it does not visit.
  - `next` on an operand of a conditional or of a logical chain leaves out
    that path of the branch, whatever the operand is.
  - `if` and `else` leave out one clause of an if statement, and its path. }

interface

uses
  Generics.Collections,

  Goccia.AST.Node,
  Goccia.Coverage.Hints;

type
  TGocciaCoverageRange = record
    StartOffset: Integer;
    EndOffset: Integer;
  end;

  TGocciaCoverageIgnoredCode = class
  private
    { Disjoint and in source order. }
    FRanges: array of TGocciaCoverageRange;
    FHints: TDictionary<TGocciaASTNode, TGocciaCoverageHintKind>;
  public
    { AProgram.CoverageHints has items. }
    constructor Create(const AProgram: TGocciaProgram);
    destructor Destroy; override;
    { Whether what starts at AOffset is in code that is left out. }
    function Ignores(const AOffset: Integer): Boolean;
    { The hint that ANode's comments give it, if any. }
    function HasHint(const ANode: TGocciaASTNode;
      const AKind: TGocciaCoverageHintKind): Boolean;
  end;

{ Where a statement starts with its labels, which its span leaves out. }
function LabeledStart(const AStatement: TGocciaASTNode): Integer;

implementation

uses
  Generics.Defaults,

  Goccia.AST.Expressions,
  Goccia.AST.Statements,
  Goccia.NativeStackBounds,
  Goccia.SourceSpan,
  Goccia.TextSemantics,
  Goccia.Token;

type
  { What a hint is given to: a node, or a part of one that is a node for
    Babel (a declarator, a parameter with a default, a member, a label). }
  THintOwner = record
    Node: TGocciaASTNode;       // nil for a part
    StartOffset: Integer;
    EndOffset: Integer;
    IsVisited: Boolean;         // by the instrumenter
  end;

  TFrame = record
    Node: TGocciaASTNode;       // nil for a part
    PartKind: TGocciaASTPartKind;
    PartFlags: TGocciaASTPartFlags;
    StartOffset: Integer;
    EndOffset: Integer;
    HasDefault: Boolean;        // a parameter's
    IsPrivate: Boolean;         // a class member's
    { The last child. Its hints can be from before its parentheses to its
      start. }
    ChildHintStart: Integer;
    ChildStart: Integer;
    ChildEnd: Integer;
  end;

  THintResolver = class(TGocciaASTChildVisitor)
  private
    FCoordinates: TGocciaSourceCoordinates;
    FFrames: array of TFrame;
    FDepth: Integer;
    FHints: TGocciaCoverageHints;
    FOwners: array of THintOwner;
    FStackFloor: PtrUInt;
    function FirstHintFrom(const AOffset: Integer): Integer;
    function HintFollowsColon(const AOffset: Integer): Boolean;
    procedure Give(const AFrom, ATo: Integer; const AOwner: THintOwner);
    procedure GiveToPart(const AStart, AEnd: Integer; const AIsVisited: Boolean);
    procedure GiveToNobody(const AFrom, ATo: Integer);
    procedure LoseChildHints;
    procedure PushFrame(const ANode: TGocciaASTNode; const AStart, AEnd: Integer);
    procedure PopFrame;
    procedure GiveLabelHints(const AStatement: TGocciaStatement);
    procedure GiveLoopHeadHints(const ALoop: TGocciaASTNode);
    procedure VisitDeclarator(const AStart: Integer;
      const APattern: TGocciaASTNode; const AInitializer: TGocciaExpression;
      const ACounterIsHoisted: Boolean);
    procedure VisitChildren(const ANode: TGocciaASTNode);
    function CounterIsHoisted(const ADeclaration: TGocciaASTNode): Boolean;
    function OwnsHints(const ANode: TGocciaASTNode): Boolean;
    function IsVisited(const ANode: TGocciaASTNode): Boolean;
  public
    constructor Create(const AProgram: TGocciaProgram);
    procedure VisitChild(const ANode: TGocciaASTNode); override;
    procedure EnterPart(const AKind: TGocciaASTPartKind;
      const AStartOffset, AEndOffset: Integer;
      const AFlags: TGocciaASTPartFlags); override;
    procedure LeavePart; override;
  end;

const
  LOGICAL_OPERATORS = [gttAnd, gttOr, gttNullishCoalescing];
  INITIAL_FRAME_CAPACITY = 64;
  INITIAL_RANGE_CAPACITY = 8;

{ THintResolver }

constructor THintResolver.Create(const AProgram: TGocciaProgram);
var
  I: Integer;
begin
  inherited Create;
  FHints := AProgram.CoverageHints;
  SetLength(FOwners, Length(FHints.Items));
  for I := 0 to High(FOwners) do
    FOwners[I] := Default(THintOwner);
  FCoordinates := AProgram.Body[0].Span.Coordinates;
  FStackFloor := NativeStackWalkLimit;
  SetLength(FFrames, INITIAL_FRAME_CAPACITY);
  FDepth := 0;
  PushFrame(AProgram, 0, 0);
  AProgram.ForEachChild(Self);
end;

{ The index of the first hint at AOffset or after it. }
function THintResolver.FirstHintFrom(const AOffset: Integer): Integer;
var
  Limit, Middle: Integer;
begin
  Result := 0;
  Limit := Length(FHints.Items);
  while Result < Limit do
  begin
    Middle := (Result + Limit) div 2;
    if FHints.Items[Middle].Offset < AOffset then
      Result := Middle + 1
    else
      Limit := Middle;
  end;
end;

{ Whether a hint at AOffset is after a colon, as in `key: a = 1`. }
function THintResolver.HintFollowsColon(const AOffset: Integer): Boolean;
var
  Index, Last: Integer;
begin
  Index := FirstHintFrom(AOffset);
  if (Index = Length(FHints.Items)) or
     (FHints.Items[Index].Offset <> AOffset) then
    Exit(False);
  Last := FHints.Items[Index].CommentsStart;
  while (Last > 0) and
    IsECMAScriptWhitespaceCodePoint(Ord(FCoordinates.Text[Last])) do
    Dec(Last);
  Result := (Last > 0) and (FCoordinates.Text[Last] = ':');
end;

{ The hints from AFrom through ATo are AOwner's. An outer node is given its
  hints after the nodes in it, and so takes them from those. }
procedure THintResolver.Give(const AFrom, ATo: Integer;
  const AOwner: THintOwner);
var
  I: Integer;
begin
  I := FirstHintFrom(AFrom);
  while (I < Length(FHints.Items)) and (FHints.Items[I].Offset <= ATo) do
  begin
    FOwners[I] := AOwner;
    Inc(I);
  end;
end;

procedure THintResolver.GiveToPart(const AStart, AEnd: Integer;
  const AIsVisited: Boolean);
var
  Owner: THintOwner;
begin
  Owner.Node := nil;
  Owner.StartOffset := AStart;
  Owner.EndOffset := AEnd;
  Owner.IsVisited := AIsVisited;
  Give(AStart, AStart, Owner);
end;

procedure THintResolver.GiveToNobody(const AFrom, ATo: Integer);
begin
  Give(AFrom, ATo, Default(THintOwner));
end;

{ The instrumenter puts a counter around some values before it visits them,
  and Babel moves the value's comments to what is then around it. }
procedure THintResolver.LoseChildHints;
begin
  with FFrames[FDepth - 1] do
    GiveToNobody(ChildHintStart, ChildStart);
end;

procedure THintResolver.PushFrame(const ANode: TGocciaASTNode;
  const AStart, AEnd: Integer);
begin
  if FDepth = Length(FFrames) then
    SetLength(FFrames, FDepth * 2);
  FFrames[FDepth] := Default(TFrame);
  FFrames[FDepth].Node := ANode;
  FFrames[FDepth].StartOffset := AStart;
  FFrames[FDepth].EndOffset := AEnd;
  FFrames[FDepth].ChildHintStart := -1;
  FFrames[FDepth].ChildStart := -2;
  Inc(FDepth);
end;

procedure THintResolver.PopFrame;
begin
  Dec(FDepth);
end;

{ A label is a statement of its own, around the one it labels. }
procedure THintResolver.GiveLabelHints(const AStatement: TGocciaStatement);
var
  I: Integer;
begin
  for I := 0 to AStatement.LabelCount - 1 do
    GiveToPart(AStatement.LabelOffsets[I], AStatement.Span.EndOffset, True);
end;

{ The pattern that a loop's head declares is a declarator in a declaration for
  Babel. The tree has neither. Only the declaration's keyword has a hint that
  counts before the pattern: one before `await` or `(` is in front of no
  node. A head that declares a name alone has nothing to leave out. }
procedure THintResolver.GiveLoopHeadHints(const ALoop: TGocciaASTNode);
var
  Pattern: TGocciaDestructuringPattern;
  I, Start: Integer;
begin
  if ALoop is TGocciaForInStatement then
    Pattern := TGocciaForInStatement(ALoop).BindingPattern
  else
    Pattern := TGocciaForOfStatement(ALoop).BindingPattern;
  if not Assigned(Pattern) then
    Exit;
  GiveToPart(Pattern.Span.StartOffset, Pattern.Span.EndOffset, True);
  I := FirstHintFrom(ALoop.Span.StartOffset + 1);
  while (I < Length(FHints.Items)) and
    (FHints.Items[I].Offset < Pattern.Span.StartOffset) do
  begin
    Start := FHints.Items[I].Offset;
    if FCoordinates.Text[Start + 1] in ['c', 'l', 'v'] then
      GiveToPart(Start, Pattern.Span.EndOffset, True);
    Inc(I);
  end;
end;

{ A function that a declarator names keeps its hint where the instrumenter
  puts the value's counter before the whole declaration. }
function THintResolver.CounterIsHoisted(
  const ADeclaration: TGocciaASTNode): Boolean;
var
  Parent: TFrame;
begin
  { Then the label's statement is what is around it. }
  if TGocciaStatement(ADeclaration).LabelCount > 0 then
    Exit(False);
  Parent := FFrames[FDepth - 2];
  if Parent.Node is TGocciaForStatement then
    Exit(TGocciaForStatement(Parent.Node).Body = ADeclaration);
  if Parent.Node is TGocciaForInStatement then
    Exit(TGocciaForInStatement(Parent.Node).Body = ADeclaration);
  if Parent.Node is TGocciaForOfStatement then
    Exit(TGocciaForOfStatement(Parent.Node).Body = ADeclaration);
  { A static block's statements are in the class's part. }
  if Parent.Node is TGocciaBlockStatement then
    Exit(not ((FDepth > 2) and (FFrames[FDepth - 3].Node = nil) and
      (FFrames[FDepth - 3].PartKind = apkStaticBlock)));
  Result := Assigned(Parent.Node) and not (Parent.Node is TGocciaCaseClause);
end;

procedure THintResolver.VisitDeclarator(const AStart: Integer;
  const APattern: TGocciaASTNode; const AInitializer: TGocciaExpression;
  const ACounterIsHoisted: Boolean);
begin
  VisitChild(APattern);
  VisitChild(AInitializer);
  if not (ACounterIsHoisted and
    ((AInitializer is TGocciaArrowFunctionExpression) or
     (AInitializer is TGocciaFunctionExpression))) then
    LoseChildHints;
  GiveToPart(AStart, FFrames[FDepth - 1].ChildEnd, True);
end;

procedure THintResolver.VisitChildren(const ANode: TGocciaASTNode);
var
  Hoisted: Boolean;
  I: Integer;
  Destructuring: TGocciaDestructuringDeclaration;
  Properties: TObjectList<TGocciaDestructuringProperty>;
  Variables: TArray<TGocciaVariableInfo>;
begin
  if ANode is TGocciaDestructuringDeclaration then
  begin
    Destructuring := TGocciaDestructuringDeclaration(ANode);
    VisitDeclarator(Destructuring.Pattern.Span.StartOffset,
      Destructuring.Pattern, Destructuring.Initializer,
      CounterIsHoisted(ANode));
    Exit;
  end;
  if ANode is TGocciaObjectDestructuringPattern then
  begin
    Properties := TGocciaObjectDestructuringPattern(ANode).Properties;
    for I := 0 to Properties.Count - 1 do
    begin
      VisitChild(Properties[I].KeyExpression);
      VisitChild(Properties[I].Pattern);
      // The `a = 1` of `{ a = 1 }` is a property and its pattern: a hint is
      // the property's, which the instrumenter does not visit.
      if (Properties[I].Pattern is TGocciaAssignmentDestructuringPattern) and
         not HintFollowsColon(FFrames[FDepth - 1].ChildStart) then
        LoseChildHints;
    end;
    Exit;
  end;
  if ANode is TGocciaVariableDeclaration then
    Variables := TGocciaVariableDeclaration(ANode).Variables
  else if ANode is TGocciaUsingDeclaration then
    Variables := TGocciaUsingDeclaration(ANode).Variables
  else
  begin
    ANode.ForEachChild(Self);
    { The value of a default. }
    if ANode is TGocciaAssignmentDestructuringPattern then
      LoseChildHints
    else if (ANode is TGocciaForInStatement) or
            (ANode is TGocciaForOfStatement) then
      GiveLoopHeadHints(ANode);
    Exit;
  end;
  Hoisted := CounterIsHoisted(ANode);
  for I := 0 to High(Variables) do
    { A name alone has nothing in it to leave out. }
    if Variables[I].HasInitializer then
      if Assigned(Variables[I].Pattern) then
        VisitDeclarator(Variables[I].Pattern.Span.StartOffset,
          Variables[I].Pattern, Variables[I].Initializer, Hoisted)
      else
        VisitDeclarator(Variables[I].NameOffset, nil, Variables[I].Initializer,
          Hoisted);
end;

{ The tree has nodes for what is one node with the member or the declaration
  around it for Babel. }
function THintResolver.OwnsHints(const ANode: TGocciaASTNode): Boolean;
var
  Parent: TFrame;
begin
  if (ANode is TGocciaClassMethod) or
     (ANode is TGocciaObjectMethodDefinition) or
     (ANode is TGocciaGetterExpression) or
     (ANode is TGocciaSetterExpression) then
    Exit(False);
  Parent := FFrames[FDepth - 1];
  if ANode is TGocciaFunctionExpression then
    Exit(not ((Parent.Node is TGocciaFunctionDeclaration) or
      (Parent.Node is TGocciaObjectMethodDefinition) or
      (not Assigned(Parent.Node) and (apfMethod in Parent.PartFlags))));
  Result := not ((ANode is TGocciaBlockStatement) and
    not Assigned(Parent.Node) and (Parent.PartKind = apkStaticBlock));
end;

{ The class that ANode declares under AParent, or nil. `export default class` is
  a declaration for Babel and an expression in the tree. }
function DeclaredClass(
  const ANode, AParent: TGocciaASTNode): TGocciaClassDefinition;
begin
  if ANode is TGocciaClassDeclaration then
    Exit(TGocciaClassDeclaration(ANode).ClassDefinition);
  if (ANode is TGocciaClassExpression) and
     (AParent is TGocciaExportDefaultDeclaration) and
     TGocciaExportDefaultDeclaration(AParent).IsDirectDeclaration then
    Exit(TGocciaClassExpression(ANode).ClassDefinition);
  Result := nil;
end;

{ Whether the instrumenter's visitor has an entry for nodes of ANode's type. }
function THintResolver.IsVisited(const ANode: TGocciaASTNode): Boolean;
begin
  if ANode is TGocciaBinaryExpression then
    Exit(TGocciaBinaryExpression(ANode).Operator in LOGICAL_OPERATORS);
  if ANode is TGocciaClassExpression then
    Exit(Assigned(DeclaredClass(ANode, FFrames[FDepth - 1].Node)));
  Result := (ANode is TGocciaStatement) or
    (ANode is TGocciaCaseClause) or
    (ANode is TGocciaFunctionExpression) or
    (ANode is TGocciaArrowFunctionExpression) or
    (ANode is TGocciaConditionalExpression) or
    (ANode is TGocciaAssignmentDestructuringPattern);
end;

{ Whether ANode's span is its whole extent. An operator's starts at the
  operator or at an operand, and never includes parentheses. }
function HasWholeSpan(const ANode: TGocciaASTNode): Boolean;
begin
  Result := not (ANode is TGocciaExpression) or
    (ANode is TGocciaFunctionExpression) or
    (ANode is TGocciaArrowFunctionExpression) or
    (ANode is TGocciaClassExpression) or
    (ANode is TGocciaObjectExpression) or
    (ANode is TGocciaArrayExpression) or
    (ANode is TGocciaTemplateWithInterpolationExpression);
end;

procedure THintResolver.VisitChild(const ANode: TGocciaASTNode);
var
  Here: Byte;
  Frame: TFrame;
  HintStart, NodeEnd: Integer;
  Owner: THintOwner;
  Declared: TGocciaClassDefinition;
begin
  if not Assigned(ANode) then
    Exit;
  { The compiler refuses a tree that is deeper than the stack. }
  if PtrUInt(@Here) < FStackFloor then
    Exit;
  CountStep;
  PushFrame(ANode, ANode.Span.StartOffset, ANode.Span.EndOffset);
  VisitChildren(ANode);
  PopFrame;
  Frame := FFrames[FDepth];
  if ANode.Span.Coordinates <> FCoordinates then
    Exit;

  HintStart := Frame.StartOffset;
  NodeEnd := Frame.EndOffset;
  if (ANode is TGocciaExpression) and
     TGocciaExpression(ANode).Parenthesized and
     TGocciaExpression(ANode).HasParenRange then
  begin
    if TGocciaExpression(ANode).ParenStartOffset < HintStart then
      HintStart := TGocciaExpression(ANode).ParenStartOffset;
    if TGocciaExpression(ANode).ParenEndOffset > NodeEnd then
      NodeEnd := TGocciaExpression(ANode).ParenEndOffset;
  end;

  if OwnsHints(ANode) then
  begin
    Owner.Node := ANode;
    Owner.StartOffset := Frame.StartOffset;
    Owner.EndOffset := Frame.EndOffset;
    Owner.IsVisited := IsVisited(ANode);
    Give(HintStart, Frame.StartOffset, Owner);
  end;
  if ANode is TGocciaStatement then
    GiveLabelHints(TGocciaStatement(ANode));

  with FFrames[FDepth - 1] do
  begin
    ChildHintStart := HintStart;
    ChildStart := Frame.StartOffset;
    ChildEnd := NodeEnd;
    if not Assigned(Node) then
    begin
      if (PartKind = apkParameter) and
         not (ANode is TGocciaDestructuringPattern) then
        HasDefault := True;
    end
    else if not HasWholeSpan(Node) then
    begin
      if HintStart < StartOffset then
        StartOffset := HintStart;
      if NodeEnd > EndOffset then
        EndOffset := NodeEnd;
    end;
  end;

  { A class expression's superclass has no counter put around it. }
  if FDepth > 1 then
  begin
    Declared := DeclaredClass(FFrames[FDepth - 1].Node,
      FFrames[FDepth - 2].Node);
    if Assigned(Declared) and (Declared.SuperClassExpression = ANode) then
      LoseChildHints;
  end;
end;

procedure THintResolver.EnterPart(const AKind: TGocciaASTPartKind;
  const AStartOffset, AEndOffset: Integer; const AFlags: TGocciaASTPartFlags);
begin
  if (AKind = apkKeyIdentifier) and
     (Copy(FCoordinates.Text, AStartOffset + 1, 1) = '#') then
    FFrames[FDepth - 1].IsPrivate := True;
  PushFrame(nil, AStartOffset, AEndOffset);
  FFrames[FDepth - 1].PartKind := AKind;
  FFrames[FDepth - 1].PartFlags := AFlags;
end;

procedure THintResolver.LeavePart;
var
  Part: TFrame;
begin
  Part := FFrames[FDepth - 1];
  { The values of a default and of a field. }
  if Part.HasDefault or (Part.PartKind = apkClassField) then
    LoseChildHints;
  PopFrame;
  if Part.EndOffset <= Part.StartOffset then
    Exit;
  case Part.PartKind of
    apkProperty:
      GiveToPart(Part.StartOffset, Part.EndOffset, apfMethod in Part.PartFlags);
    apkParameter:
      if Part.HasDefault then
        GiveToPart(Part.StartOffset, Part.EndOffset, True);
    apkClassMethod:
      GiveToPart(Part.StartOffset, Part.EndOffset, not Part.IsPrivate);
    apkClassField:
      GiveToPart(Part.StartOffset, Part.EndOffset, True);
    apkClassAccessor, apkStaticBlock:
      GiveToPart(Part.StartOffset, Part.EndOffset, False);
  end;
end;

{ TGocciaCoverageIgnoredCode }

function LabeledStart(const AStatement: TGocciaASTNode): Integer;
var
  Statement: TGocciaStatement;
begin
  Result := AStatement.Span.StartOffset;
  if not (AStatement is TGocciaStatement) then
    Exit;
  Statement := TGocciaStatement(AStatement);
  if Statement.LabelCount > 0 then
    Result := Statement.LabelOffsets[Statement.LabelCount - 1];
end;

function CompareRanges({$IFDEF GOCCIA_FPC_CONSTREF_COMPARERS}constref{$ELSE}const{$ENDIF}
  ALeft, ARight: TGocciaCoverageRange): Integer;
begin
  Result := ALeft.StartOffset - ARight.StartOffset;
end;

constructor TGocciaCoverageIgnoredCode.Create(const AProgram: TGocciaProgram);
var
  Resolver: THintResolver;
  Count: Integer;

  procedure Ignore(const AStart, AEnd: Integer);
  begin
    if Count = Length(FRanges) then
      SetLength(FRanges, Count * 2 + INITIAL_RANGE_CAPACITY);
    FRanges[Count].StartOffset := AStart;
    FRanges[Count].EndOffset := AEnd;
    Inc(Count);
  end;

  procedure IgnoreClause(const AClause: TGocciaASTNode);
  begin
    if Assigned(AClause) then
      Ignore(LabeledStart(AClause), AClause.Span.EndOffset);
  end;

  { Of a node's hints the last one counts. }
  procedure ReadHints;
  var
    J: Integer;
  begin
    for J := 0 to High(Resolver.FOwners) do
      if Assigned(Resolver.FOwners[J].Node) then
        FHints.AddOrSetValue(Resolver.FOwners[J].Node,
          Resolver.FHints.Items[J].Kind);
    for J := 0 to High(Resolver.FOwners) do
      with Resolver.FOwners[J] do
        if Assigned(Node) then
        begin
          if IsVisited and HasHint(Node, chkNext) then
            Ignore(StartOffset, EndOffset)
          else if Node is TGocciaIfStatement then
            if HasHint(Node, chkIf) then
              IgnoreClause(TGocciaIfStatement(Node).Consequent)
            else
              IgnoreClause(TGocciaIfStatement(Node).Alternate);
        end
        else if IsVisited and (Resolver.FHints.Items[J].Kind = chkNext) then
          Ignore(StartOffset, EndOffset);
  end;

  procedure JoinRanges;
  var
    J, Last: Integer;
  begin
    SetLength(FRanges, Count);
    if Count = 0 then
      Exit;
    TArrayHelper<TGocciaCoverageRange>.Sort(FRanges,
      TComparer<TGocciaCoverageRange>.Construct(CompareRanges));
    Last := 0;
    for J := 1 to Count - 1 do
      if FRanges[J].StartOffset <= FRanges[Last].EndOffset then
      begin
        if FRanges[J].EndOffset > FRanges[Last].EndOffset then
          FRanges[Last].EndOffset := FRanges[J].EndOffset;
      end
      else
      begin
        Inc(Last);
        FRanges[Last] := FRanges[J];
      end;
    SetLength(FRanges, Last + 1);
  end;

begin
  inherited Create;
  FHints := TDictionary<TGocciaASTNode, TGocciaCoverageHintKind>.Create;
  Count := 0;
  if AProgram.Body.Count = 0 then
    Exit;
  Resolver := THintResolver.Create(AProgram);
  try
    ReadHints;
  finally
    Resolver.Free;
  end;
  JoinRanges;
end;

destructor TGocciaCoverageIgnoredCode.Destroy;
begin
  FHints.Free;
  inherited;
end;

function TGocciaCoverageIgnoredCode.Ignores(const AOffset: Integer): Boolean;
var
  Index, Limit, Middle: Integer;
begin
  { The first range that ends after AOffset. }
  Index := 0;
  Limit := Length(FRanges);
  while Index < Limit do
  begin
    Middle := (Index + Limit) div 2;
    if FRanges[Middle].EndOffset <= AOffset then
      Index := Middle + 1
    else
      Limit := Middle;
  end;
  Result := (Index < Length(FRanges)) and
    (FRanges[Index].StartOffset <= AOffset);
end;

function TGocciaCoverageIgnoredCode.HasHint(const ANode: TGocciaASTNode;
  const AKind: TGocciaCoverageHintKind): Boolean;
var
  Kind: TGocciaCoverageHintKind;
begin
  Result := FHints.TryGetValue(ANode, Kind) and (Kind = AKind);
end;

end.
