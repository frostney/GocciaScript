unit Goccia.AST.BindingPatterns;

{$I Goccia.inc}

interface

uses
  Generics.Collections,

  Goccia.AST.Expressions,
  Goccia.AST.Node,
  Goccia.AST.Statements,
  Goccia.OrderedStringMap,
  Goccia.Profiler.Compile,
  Goccia.UnicodeStringList;

type
  TGocciaVarBindingNameCollectionMode = (
    vbnStandard,
    vbnNonStrictScriptCompatibility
  );

{ Whether VarDeclaredNames also takes the block-level function declarations
  that ES2026 B.3.2 gives a var binding: in non-strict code of an engine with
  the non-strict compatibility profile. }
function VarBindingNameCollectionMode(
  const ANonStrictMode, ACompatibilityNonStrictMode: Boolean):
  TGocciaVarBindingNameCollectionMode;

{ AProfile, the compile profile when one is on, counts the lookups that keep
  the names unique (Goccia.Profiler.Compile). }
function BindingNameSeen(const ANames: TUnicodeStringList; const AName: string;
  const AProfile: TGocciaCompileProfiler): Boolean;
procedure CollectPatternBindingNames(const APattern: TGocciaDestructuringPattern;
  const ANames: TUnicodeStringList; const AUnique: Boolean = False;
  const AProfile: TGocciaCompileProfiler = nil);
procedure CollectVariableInfoBindingNames(const AInfo: TGocciaVariableInfo;
  const ANames: TUnicodeStringList; const AUnique: Boolean = False;
  const AProfile: TGocciaCompileProfiler = nil);
procedure CollectVariableDeclarationBindingNames(
  const ADeclaration: TGocciaVariableDeclaration;
  const ANames: TUnicodeStringList;
  const AUnique: Boolean = False;
  const AProfile: TGocciaCompileProfiler = nil);
function ParameterListBindsName(const AParameters: TGocciaParameterArray;
  const AName: string): Boolean;
{ Where a repeated name is, for its early error (#2769): the offset of a
  binding of AName, counted in the order the matching collector lists the
  names (CollectPatternBindingNames, CollectLexicallyDeclaredNames,
  CollectVarBindingNamesFromNode), AOccurrence from 0; 0 when none is
  recorded. They walk the tree again, so only an error's path calls them; no
  position is stored per name. A function declaration in a block, which the
  caller lists as a lexical name, is found by LexicalBindingNameOffset too. }
function PatternBindingNameOffset(const APattern: TGocciaDestructuringPattern;
  const AName: string; const AOccurrence: Integer = 0): Integer;
function LexicalBindingNameOffset(const ANode: TGocciaASTNode;
  const AName: string; const AOccurrence: Integer = 0): Integer;
function VarBindingNameOffset(const ANode: TGocciaASTNode;
  const AName: string): Integer;
{ how many of the first ACount names of ANames are AName: which occurrence a
  name repeated at ACount is, for the offset finders above }
function CountNameBefore(const ANames: TUnicodeStringList; const AName: string;
  const ACount: Integer): Integer;
{ The offset of the first parameter binding, in source order, whose name an
  earlier one binds, as ParameterListHasDuplicateBindingNames finds it; 0
  when there is none or its place is not recorded. }
function ParameterListDuplicateBindingOffset(
  const AParameters: TGocciaParameterArray): Integer;
function ParameterListHasDuplicateBindingNames(
  const AParameters: TGocciaParameterArray;
  const AProfile: TGocciaCompileProfiler = nil): Boolean;
function ParameterListIsSimple(
  const AParameters: TGocciaParameterArray): Boolean;
function ParameterListContainsExpressionClass(
  const AParameters: TGocciaParameterArray;
  const AExpressionClass: TClass): Boolean;
procedure CollectVarBindingNamesFromNode(const ANode: TGocciaASTNode;
  const ANames: TUnicodeStringList;
  const AMode: TGocciaVarBindingNameCollectionMode = vbnStandard);
{ Appends the names that ANode declares with `var` itself, in its declaration
  or its loop head. What the statements inside it declare is left out. }
procedure CollectOwnVarBindingNames(const ANode: TGocciaASTNode;
  const ANames: TUnicodeStringList);
procedure CollectVarBindingNamesFromStatements(
  const AStatements: TObjectList<TGocciaStatement>;
  const ANames: TUnicodeStringList;
  const AMode: TGocciaVarBindingNameCollectionMode = vbnStandard);
procedure CollectVarBindingNamesFromNodes(
  const ANodes: TObjectList<TGocciaASTNode>;
  const ANames: TUnicodeStringList;
  const AMode: TGocciaVarBindingNameCollectionMode = vbnStandard);
{ Appends the names ANode binds lexically as a statement-list item that is
  not a function declaration (ES2026 §8.2.4 LexicallyDeclaredNames,
  §8.2.8 TopLevelLexicallyDeclaredNames): its let, const or using bindings,
  its class or enum name, imports, and named default declarations. A function
  declaration, whose name a block binds lexically but a function body or
  static block binds as a var, and any other node append nothing. A name is
  appended once per binding, so a repeated one appears twice. }
procedure CollectLexicallyDeclaredNames(const ANode: TGocciaASTNode;
  const ANames: TUnicodeStringList);

implementation

uses
  Goccia.ClassMask,
  Goccia.NativeLimits,
  Goccia.ThreadState;

function VarBindingNameCollectionMode(
  const ANonStrictMode, ACompatibilityNonStrictMode: Boolean):
  TGocciaVarBindingNameCollectionMode;
begin
  if ANonStrictMode and ACompatibilityNonStrictMode then
    Result := vbnNonStrictScriptCompatibility
  else
    Result := vbnStandard;
end;

// One lookup of a unique-name list and the names it compared
// (TUnicodeStringList.FindString: 1 once the list is hashed).
procedure CountBindingNameLookup(const AProfile: TGocciaCompileProfiler;
  const AProbes: Integer);
begin
  AProfile.CountLookup(ccBindingNameLookups, ccBindingNameProbes, AProbes);
end;

// A list of a declaration's or a parameter list's names is as long as its
// source: a look at the run's limits at every COMPILE_LIMIT_STEPS-th item
// (Goccia.NativeLimits CheckCompileLimits).
procedure LimitStepAt(const AIndex: Integer); inline;
begin
  if (AIndex mod COMPILE_LIMIT_STEPS) = COMPILE_LIMIT_STEPS - 1 then
    CheckCompileLimitsNow;
end;

function BindingNameSeen(const ANames: TUnicodeStringList; const AName: string;
  const AProfile: TGocciaCompileProfiler): Boolean;
var
  Probes: Integer;
begin
  Result := ANames.FindString(AName, Probes);
  if Assigned(AProfile) then
    CountBindingNameLookup(AProfile, Probes);
end;

procedure AddBindingName(const ANames: TUnicodeStringList;
  const AName: string;
  const AUnique: Boolean; const AProfile: TGocciaCompileProfiler = nil);
var
  Found: Boolean;
  Probes: Integer;
begin
  if AName = '' then
    Exit;
  if not AUnique then
  begin
    ANames.Add(AName);
    Exit;
  end;
  Found := ANames.FindString(AName, Probes);
  if Assigned(AProfile) then
    CountBindingNameLookup(AProfile, Probes);
  if not Found then
    ANames.Add(AName);
end;

procedure CollectPatternBindingNames(const APattern: TGocciaDestructuringPattern;
  const ANames: TUnicodeStringList; const AUnique: Boolean;
  const AProfile: TGocciaCompileProfiler);
var
  ObjPat: TGocciaObjectDestructuringPattern;
  ArrPat: TGocciaArrayDestructuringPattern;
  I: Integer;
begin
  if not Assigned(APattern) then
    Exit;

  if APattern is TGocciaIdentifierDestructuringPattern then
    AddBindingName(ANames,
      TGocciaIdentifierDestructuringPattern(APattern).Name, AUnique, AProfile)
  else if APattern is TGocciaObjectDestructuringPattern then
  begin
    ObjPat := TGocciaObjectDestructuringPattern(APattern);
    for I := 0 to ObjPat.Properties.Count - 1 do
    begin
      LimitStepAt(I);
      CollectPatternBindingNames(ObjPat.Properties[I].Pattern, ANames, AUnique,
        AProfile);
    end;
  end
  else if APattern is TGocciaArrayDestructuringPattern then
  begin
    ArrPat := TGocciaArrayDestructuringPattern(APattern);
    for I := 0 to ArrPat.Elements.Count - 1 do
    begin
      LimitStepAt(I);
      CollectPatternBindingNames(ArrPat.Elements[I], ANames, AUnique,
        AProfile);
    end;
  end
  else if APattern is TGocciaAssignmentDestructuringPattern then
    CollectPatternBindingNames(
      TGocciaAssignmentDestructuringPattern(APattern).Left, ANames, AUnique,
      AProfile)
  else if APattern is TGocciaRestDestructuringPattern then
    CollectPatternBindingNames(
      TGocciaRestDestructuringPattern(APattern).Argument, ANames, AUnique,
      AProfile);
end;

procedure CollectVariableInfoBindingNames(const AInfo: TGocciaVariableInfo;
  const ANames: TUnicodeStringList; const AUnique: Boolean;
  const AProfile: TGocciaCompileProfiler);
begin
  if AInfo.IsPattern or Assigned(AInfo.Pattern) then
    CollectPatternBindingNames(AInfo.Pattern, ANames, AUnique, AProfile)
  else
    AddBindingName(ANames, AInfo.Name, AUnique, AProfile);
end;

procedure CollectVariableDeclarationBindingNames(
  const ADeclaration: TGocciaVariableDeclaration;
  const ANames: TUnicodeStringList;
  const AUnique: Boolean;
  const AProfile: TGocciaCompileProfiler);
var
  I: Integer;
begin
  for I := 0 to High(ADeclaration.Variables) do
  begin
    LimitStepAt(I);
    CollectVariableInfoBindingNames(ADeclaration.Variables[I], ANames,
      AUnique, AProfile);
  end;
end;

function ParameterListBindsName(const AParameters: TGocciaParameterArray;
  const AName: string): Boolean;
var
  I: Integer;
  Names: TUnicodeStringList;
begin
  for I := 0 to High(AParameters) do
  begin
    if AParameters[I].IsPattern then
    begin
      Names := TUnicodeStringList.Create;
      try
        CollectPatternBindingNames(AParameters[I].Pattern, Names, True);
        if Names.HasString(AName) then
          Exit(True);
      finally
        Names.Free;
      end;
    end
    else if AParameters[I].Name = AName then
      Exit(True);
  end;

  Result := False;
end;

function ParameterListHasDuplicateBindingNames(
  const AParameters: TGocciaParameterArray;
  const AProfile: TGocciaCompileProfiler): Boolean;
var
  I, J: Integer;
  Names, PatternNames: TUnicodeStringList;

  function AddBindingName(const AName: string): Boolean;
  var
    Probes: Integer;
  begin
    if AName = '' then
      Exit(False);
    Result := Names.FindString(AName, Probes);
    if Assigned(AProfile) then
      CountBindingNameLookup(AProfile, Probes);
    if Result then
      Exit(True);
    Names.Add(AName);
    Result := False;
  end;
begin
  Names := TUnicodeStringList.Create;
  PatternNames := TUnicodeStringList.Create;
  try
    for I := 0 to High(AParameters) do
    begin
      LimitStepAt(I);
      if AParameters[I].IsPattern then
      begin
        PatternNames.Clear;
        CollectPatternBindingNames(AParameters[I].Pattern, PatternNames);
        for J := 0 to PatternNames.Count - 1 do
          if AddBindingName(PatternNames[J]) then
            Exit(True);
      end
      else if AddBindingName(AParameters[I].Name) then
        Exit(True);
    end;
  finally
    PatternNames.Free;
    Names.Free;
  end;
  Result := False;
end;

{ the binding offsets of #2769's errors: each walks what its collector walks,
  in the same order, counting the bindings of AName down from ARemaining }
function FindPatternBindingNameOffset(
  const APattern: TGocciaDestructuringPattern; const AName: string;
  var ARemaining: Integer): Integer;
var
  ObjPat: TGocciaObjectDestructuringPattern;
  ArrPat: TGocciaArrayDestructuringPattern;
  I: Integer;
begin
  Result := 0;
  if not Assigned(APattern) then
    Exit;
  if APattern is TGocciaIdentifierDestructuringPattern then
  begin
    if TGocciaIdentifierDestructuringPattern(APattern).Name = AName then
    begin
      if ARemaining = 0 then
        Exit(APattern.Span.StartOffset);
      Dec(ARemaining);
    end;
  end
  else if APattern is TGocciaObjectDestructuringPattern then
  begin
    ObjPat := TGocciaObjectDestructuringPattern(APattern);
    for I := 0 to ObjPat.Properties.Count - 1 do
    begin
      Result := FindPatternBindingNameOffset(ObjPat.Properties[I].Pattern,
        AName, ARemaining);
      if Result > 0 then
        Exit;
    end;
  end
  else if APattern is TGocciaArrayDestructuringPattern then
  begin
    ArrPat := TGocciaArrayDestructuringPattern(APattern);
    for I := 0 to ArrPat.Elements.Count - 1 do
    begin
      Result := FindPatternBindingNameOffset(ArrPat.Elements[I], AName,
        ARemaining);
      if Result > 0 then
        Exit;
    end;
  end
  else if APattern is TGocciaAssignmentDestructuringPattern then
    Result := FindPatternBindingNameOffset(
      TGocciaAssignmentDestructuringPattern(APattern).Left, AName, ARemaining)
  else if APattern is TGocciaRestDestructuringPattern then
    Result := FindPatternBindingNameOffset(
      TGocciaRestDestructuringPattern(APattern).Argument, AName, ARemaining);
end;

function PatternBindingNameOffset(const APattern: TGocciaDestructuringPattern;
  const AName: string; const AOccurrence: Integer): Integer;
var
  Remaining: Integer;
begin
  Remaining := AOccurrence;
  Result := FindPatternBindingNameOffset(APattern, AName, Remaining);
end;

{ a declaration's names, as CollectVariableInfoBindingNames lists them }
function FindVariableBindingNameOffset(
  const AVariables: array of TGocciaVariableInfo; const AName: string;
  var ARemaining: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(AVariables) do
    if AVariables[I].IsPattern or Assigned(AVariables[I].Pattern) then
    begin
      Result := FindPatternBindingNameOffset(AVariables[I].Pattern, AName,
        ARemaining);
      if Result > 0 then
        Exit;
    end
    else if AVariables[I].Name = AName then
    begin
      if ARemaining = 0 then
        Exit(AVariables[I].NameOffset);
      Dec(ARemaining);
    end;
end;

function CountNameBefore(const ANames: TUnicodeStringList; const AName: string;
  const ACount: Integer): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to ACount - 1 do
    if ANames[I] = AName then
      Inc(Result);
end;

function ParameterListDuplicateBindingOffset(
  const AParameters: TGocciaParameterArray): Integer;
var
  I, J: Integer;
  Names, PatternNames: TUnicodeStringList;
begin
  Result := 0;
  Names := TUnicodeStringList.Create;
  PatternNames := TUnicodeStringList.Create;
  try
    for I := 0 to High(AParameters) do
      if AParameters[I].IsPattern then
      begin
        PatternNames.Clear;
        CollectPatternBindingNames(AParameters[I].Pattern, PatternNames);
        for J := 0 to PatternNames.Count - 1 do
        begin
          if PatternNames[J] = '' then
            Continue;
          if Names.HasString(PatternNames[J]) then
            Exit(PatternBindingNameOffset(AParameters[I].Pattern,
              PatternNames[J], CountNameBefore(PatternNames, PatternNames[J], J)));
          Names.Add(PatternNames[J]);
        end;
      end
      else if AParameters[I].Name <> '' then
      begin
        if Names.HasString(AParameters[I].Name) then
        begin
          // a rest parameter starts at its `...`, not at its name
          if AParameters[I].IsRest then
            Exit(AParameters[I].RestNameOffset);
          if AParameters[I].EndOffset > AParameters[I].StartOffset then
            Exit(AParameters[I].StartOffset);
          Exit(0);
        end;
        Names.Add(AParameters[I].Name);
      end;
  finally
    PatternNames.Free;
    Names.Free;
  end;
end;

function ParameterListIsSimple(
  const AParameters: TGocciaParameterArray): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(AParameters) do
    if AParameters[I].IsRest or AParameters[I].IsPattern or
       Assigned(AParameters[I].DefaultValue) then
      Exit(False);
  Result := True;
end;

function PatternContainsExpressionClass(
  const APattern: TGocciaDestructuringPattern;
  const AExpressionClass: TClass): Boolean; forward;

function ExpressionContainsClass(const AExpr: TGocciaExpression;
  const AExpressionClass: TClass): Boolean; forward;

{ What a class evaluates in the code around it: its decorators, its heritage
  and its members' decorators and computed keys, and none of its bodies
  (ES2026 §8.5.1 Contains, §8.5.2 ComputedPropertyContains). The element array
  holds every member that has a decorator or a computed key. }
function ClassContainsExpressionClass(
  const ADefinition: TGocciaClassDefinition;
  const AExpressionClass: TClass): Boolean;

  function DecoratorsContain(const ADecorators: TGocciaDecoratorList): Boolean;
  var
    J: Integer;
  begin
    for J := 0 to High(ADecorators) do
      if ExpressionContainsClass(ADecorators[J], AExpressionClass) then
        Exit(True);
    Result := False;
  end;

var
  I: Integer;
begin
  if DecoratorsContain(ADefinition.Decorators) or
     ExpressionContainsClass(ADefinition.SuperClassExpression,
       AExpressionClass) then
    Exit(True);
  for I := 0 to High(ADefinition.FElements) do
    if DecoratorsContain(ADefinition.FElements[I].Decorators) or
       (ADefinition.FElements[I].IsComputed and ExpressionContainsClass(
         ADefinition.FElements[I].ComputedKeyExpression,
         AExpressionClass)) then
      Exit(True);
  Result := False;
end;

function ExpressionContainsClass(const AExpr: TGocciaExpression;
  const AExpressionClass: TClass): Boolean;
var
  ArrayExpr: TGocciaArrayExpression;
  ArrowExpr: TGocciaArrowFunctionExpression;
  CallExpr: TGocciaCallExpression;
  FuncExpr: TGocciaFunctionExpression;
  ImportExpr: TGocciaImportCallExpression;
  MatchClause: TGocciaMatchClause;
  MemberExpr: TGocciaMemberExpression;
  NewExpr: TGocciaNewExpression;
  ObjectExpr: TGocciaObjectExpression;
  Pair: TPair<TGocciaExpression, TGocciaExpression>;
  I: Integer;
begin
  if not Assigned(AExpr) then
    Exit(False);

  if AExpr.InheritsFrom(AExpressionClass) then
    Exit(True)
  else if AExpr is TGocciaCallExpression then
  begin
    CallExpr := TGocciaCallExpression(AExpr);
    if ExpressionContainsClass(CallExpr.Callee, AExpressionClass) then
      Exit(True);
    for I := 0 to CallExpr.Arguments.Count - 1 do
      if ExpressionContainsClass(CallExpr.Arguments[I], AExpressionClass) then
        Exit(True);
  end
  else if AExpr is TGocciaMemberExpression then
  begin
    MemberExpr := TGocciaMemberExpression(AExpr);
    if ExpressionContainsClass(MemberExpr.ObjectExpr, AExpressionClass) then
      Exit(True);
    if MemberExpr.Computed and
       ExpressionContainsClass(MemberExpr.PropertyExpression,
         AExpressionClass) then
      Exit(True);
  end
  else if AExpr is TGocciaBinaryExpression then
    Exit(ExpressionContainsClass(TGocciaBinaryExpression(AExpr).Left,
      AExpressionClass) or ExpressionContainsClass(
      TGocciaBinaryExpression(AExpr).Right, AExpressionClass))
  else if AExpr is TGocciaSequenceExpression then
  begin
    for I := 0 to TGocciaSequenceExpression(AExpr).Expressions.Count - 1 do
      if ExpressionContainsClass(
        TGocciaSequenceExpression(AExpr).Expressions[I],
        AExpressionClass) then
        Exit(True);
  end
  else if AExpr is TGocciaUnaryExpression then
    Exit(ExpressionContainsClass(TGocciaUnaryExpression(AExpr).Operand,
      AExpressionClass))
  else if AExpr is TGocciaAssignmentExpression then
    Exit(ExpressionContainsClass(TGocciaAssignmentExpression(AExpr).Value,
      AExpressionClass))
  else if AExpr is TGocciaPropertyAssignmentExpression then
    Exit(ExpressionContainsClass(
      TGocciaPropertyAssignmentExpression(AExpr).ObjectExpr,
      AExpressionClass) or ExpressionContainsClass(
      TGocciaPropertyAssignmentExpression(AExpr).Value, AExpressionClass))
  else if AExpr is TGocciaComputedPropertyAssignmentExpression then
    Exit(ExpressionContainsClass(
      TGocciaComputedPropertyAssignmentExpression(AExpr).ObjectExpr,
      AExpressionClass) or ExpressionContainsClass(
      TGocciaComputedPropertyAssignmentExpression(AExpr).PropertyExpression,
      AExpressionClass) or ExpressionContainsClass(
      TGocciaComputedPropertyAssignmentExpression(AExpr).Value,
      AExpressionClass))
  else if AExpr is TGocciaCompoundAssignmentExpression then
    Exit(ExpressionContainsClass(TGocciaCompoundAssignmentExpression(AExpr).Value,
      AExpressionClass))
  else if AExpr is TGocciaPropertyCompoundAssignmentExpression then
    Exit(ExpressionContainsClass(
      TGocciaPropertyCompoundAssignmentExpression(AExpr).ObjectExpr,
      AExpressionClass) or ExpressionContainsClass(
      TGocciaPropertyCompoundAssignmentExpression(AExpr).Value,
      AExpressionClass))
  else if AExpr is TGocciaComputedPropertyCompoundAssignmentExpression then
    Exit(ExpressionContainsClass(
      TGocciaComputedPropertyCompoundAssignmentExpression(AExpr).ObjectExpr,
      AExpressionClass) or ExpressionContainsClass(
      TGocciaComputedPropertyCompoundAssignmentExpression(AExpr).PropertyExpression,
      AExpressionClass) or ExpressionContainsClass(
      TGocciaComputedPropertyCompoundAssignmentExpression(AExpr).Value,
      AExpressionClass))
  else if AExpr is TGocciaIncrementExpression then
    Exit(ExpressionContainsClass(TGocciaIncrementExpression(AExpr).Operand,
      AExpressionClass))
  else if AExpr is TGocciaArrayExpression then
  begin
    ArrayExpr := TGocciaArrayExpression(AExpr);
    for I := 0 to ArrayExpr.Elements.Count - 1 do
      if ExpressionContainsClass(ArrayExpr.Elements[I], AExpressionClass) then
        Exit(True);
  end
  else if AExpr is TGocciaObjectExpression then
  begin
    ObjectExpr := TGocciaObjectExpression(AExpr);
    for I := 0 to High(ObjectExpr.PropertySourceOrder) do
      case ObjectExpr.PropertySourceOrder[I].PropertyType of
        pstStatic:
          if ExpressionContainsClass(
            ObjectExpr.PropertySourceOrder[I].Expression,
            AExpressionClass) then
            Exit(True);
        pstComputed:
          begin
            Pair := ObjectExpr.ComputedPropertiesInOrder[
              ObjectExpr.PropertySourceOrder[I].ComputedIndex];
            if ExpressionContainsClass(Pair.Key, AExpressionClass) or
               ExpressionContainsClass(Pair.Value, AExpressionClass) then
              Exit(True);
          end;
        pstComputedGetter,
        pstComputedSetter:
          begin
            Pair := ObjectExpr.ComputedPropertiesInOrder[
              ObjectExpr.PropertySourceOrder[I].ComputedIndex];
            if ExpressionContainsClass(Pair.Key, AExpressionClass) then
              Exit(True);
          end;
      end;
  end
  else if AExpr is TGocciaYieldExpression then
    Exit(ExpressionContainsClass(TGocciaYieldExpression(AExpr).Operand,
      AExpressionClass))
  else if AExpr is TGocciaAwaitExpression then
    Exit(ExpressionContainsClass(TGocciaAwaitExpression(AExpr).Operand,
      AExpressionClass))
  else if AExpr is TGocciaConditionalExpression then
    Exit(ExpressionContainsClass(
      TGocciaConditionalExpression(AExpr).Condition, AExpressionClass) or
      ExpressionContainsClass(
        TGocciaConditionalExpression(AExpr).Consequent, AExpressionClass) or
      ExpressionContainsClass(
        TGocciaConditionalExpression(AExpr).Alternate, AExpressionClass))
  else if AExpr is TGocciaNewExpression then
  begin
    NewExpr := TGocciaNewExpression(AExpr);
    if ExpressionContainsClass(NewExpr.Callee, AExpressionClass) then
      Exit(True);
    for I := 0 to NewExpr.Arguments.Count - 1 do
      if ExpressionContainsClass(NewExpr.Arguments[I], AExpressionClass) then
        Exit(True);
  end
  else if AExpr is TGocciaImportCallExpression then
  begin
    ImportExpr := TGocciaImportCallExpression(AExpr);
    Exit(ExpressionContainsClass(ImportExpr.Specifier, AExpressionClass) or
      ExpressionContainsClass(ImportExpr.Options, AExpressionClass));
  end
  else if AExpr is TGocciaSpreadExpression then
    Exit(ExpressionContainsClass(TGocciaSpreadExpression(AExpr).Argument,
      AExpressionClass))
  else if AExpr is TGocciaTemplateWithInterpolationExpression then
  begin
    for I := 0 to TGocciaTemplateWithInterpolationExpression(AExpr).Parts.Count - 1 do
      if ExpressionContainsClass(
        TGocciaTemplateWithInterpolationExpression(AExpr).Parts[I],
        AExpressionClass) then
        Exit(True);
  end
  else if AExpr is TGocciaTaggedTemplateExpression then
  begin
    if ExpressionContainsClass(TGocciaTaggedTemplateExpression(AExpr).Tag,
       AExpressionClass) then
      Exit(True);
    for I := 0 to TGocciaTaggedTemplateExpression(AExpr).Expressions.Count - 1 do
      if ExpressionContainsClass(
        TGocciaTaggedTemplateExpression(AExpr).Expressions[I],
        AExpressionClass) then
        Exit(True);
  end
  else if AExpr is TGocciaDestructuringAssignmentExpression then
    Exit(PatternContainsExpressionClass(
      TGocciaDestructuringAssignmentExpression(AExpr).Left,
      AExpressionClass) or ExpressionContainsClass(
      TGocciaDestructuringAssignmentExpression(AExpr).Right,
      AExpressionClass))
  else if AExpr is TGocciaPrivateMemberExpression then
    Exit(ExpressionContainsClass(
      TGocciaPrivateMemberExpression(AExpr).ObjectExpr, AExpressionClass))
  else if AExpr is TGocciaPrivatePropertyAssignmentExpression then
    Exit(ExpressionContainsClass(
      TGocciaPrivatePropertyAssignmentExpression(AExpr).ObjectExpr,
      AExpressionClass) or ExpressionContainsClass(
      TGocciaPrivatePropertyAssignmentExpression(AExpr).Value,
      AExpressionClass))
  else if AExpr is TGocciaPrivatePropertyCompoundAssignmentExpression then
    Exit(ExpressionContainsClass(
      TGocciaPrivatePropertyCompoundAssignmentExpression(AExpr).ObjectExpr,
      AExpressionClass) or ExpressionContainsClass(
      TGocciaPrivatePropertyCompoundAssignmentExpression(AExpr).Value,
      AExpressionClass))
  else if AExpr is TGocciaArrowFunctionExpression then
  begin
    ArrowExpr := TGocciaArrowFunctionExpression(AExpr);
    Exit(ParameterListContainsExpressionClass(ArrowExpr.Parameters,
      AExpressionClass));
  end
  else if AExpr is TGocciaFunctionExpression then
  begin
    FuncExpr := TGocciaFunctionExpression(AExpr);
    Exit(ParameterListContainsExpressionClass(FuncExpr.Parameters,
      AExpressionClass));
  end
  else if AExpr is TGocciaObjectMethodDefinition then
    Exit(ParameterListContainsExpressionClass(
      TGocciaObjectMethodDefinition(AExpr).FunctionExpression.Parameters,
      AExpressionClass))
  else if AExpr is TGocciaClassExpression then
    Exit(ClassContainsExpressionClass(
      TGocciaClassExpression(AExpr).ClassDefinition, AExpressionClass))
  else if AExpr is TGocciaIsExpression then
    Exit(ExpressionContainsClass(TGocciaIsExpression(AExpr).Subject,
      AExpressionClass))
  else if AExpr is TGocciaMatchExpression then
  begin
    if ExpressionContainsClass(TGocciaMatchExpression(AExpr).Subject,
       AExpressionClass) then
      Exit(True);
    for I := 0 to TGocciaMatchExpression(AExpr).Clauses.Count - 1 do
    begin
      MatchClause := TGocciaMatchExpression(AExpr).Clauses[I];
      if ExpressionContainsClass(MatchClause.Expression, AExpressionClass) then
        Exit(True);
    end;
    Exit(ExpressionContainsClass(
      TGocciaMatchExpression(AExpr).DefaultExpression, AExpressionClass));
  end;

  Result := False;
end;

function PatternContainsExpressionClass(
  const APattern: TGocciaDestructuringPattern;
  const AExpressionClass: TClass): Boolean;
var
  ArrPat: TGocciaArrayDestructuringPattern;
  AssignmentPattern: TGocciaAssignmentDestructuringPattern;
  ObjPat: TGocciaObjectDestructuringPattern;
  Prop: TGocciaDestructuringProperty;
  RestPattern: TGocciaRestDestructuringPattern;
  I: Integer;
begin
  if not Assigned(APattern) then
    Exit(False);

  if APattern is TGocciaArrayDestructuringPattern then
  begin
    ArrPat := TGocciaArrayDestructuringPattern(APattern);
    for I := 0 to ArrPat.Elements.Count - 1 do
      if PatternContainsExpressionClass(ArrPat.Elements[I],
        AExpressionClass) then
        Exit(True);
  end
  else if APattern is TGocciaObjectDestructuringPattern then
  begin
    ObjPat := TGocciaObjectDestructuringPattern(APattern);
    for I := 0 to ObjPat.Properties.Count - 1 do
    begin
      Prop := ObjPat.Properties[I];
      if (Prop.Computed and ExpressionContainsClass(
          Prop.KeyExpression, AExpressionClass)) or
         PatternContainsExpressionClass(Prop.Pattern, AExpressionClass) then
        Exit(True);
    end;
  end
  else if APattern is TGocciaAssignmentDestructuringPattern then
  begin
    AssignmentPattern := TGocciaAssignmentDestructuringPattern(APattern);
    Exit(PatternContainsExpressionClass(AssignmentPattern.Left,
      AExpressionClass) or ExpressionContainsClass(AssignmentPattern.Right,
      AExpressionClass));
  end
  else if APattern is TGocciaRestDestructuringPattern then
  begin
    RestPattern := TGocciaRestDestructuringPattern(APattern);
    Exit(PatternContainsExpressionClass(RestPattern.Argument,
      AExpressionClass));
  end
  else if APattern is TGocciaMemberExpressionDestructuringPattern then
    Exit(ExpressionContainsClass(
      TGocciaMemberExpressionDestructuringPattern(APattern).Expression,
      AExpressionClass))
  else if APattern is TGocciaPrivateMemberExpressionDestructuringPattern then
    Exit(ExpressionContainsClass(
      TGocciaPrivateMemberExpressionDestructuringPattern(APattern).Expression,
      AExpressionClass));

  Result := False;
end;

function ParameterListContainsExpressionClass(
  const AParameters: TGocciaParameterArray;
  const AExpressionClass: TClass): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(AParameters) do
  begin
    if AParameters[I].IsPattern and
       PatternContainsExpressionClass(AParameters[I].Pattern,
         AExpressionClass) then
      Exit(True);
    if ExpressionContainsClass(AParameters[I].DefaultValue,
       AExpressionClass) then
      Exit(True);
  end;
  Result := False;
end;

threadvar   { per thread: each one fills its own, so none reads a half-written entry }
  { thread-owned: what holds of a Pascal class, whichever engine asks }
  VarMaskCache: TClassMaskCache;
const
  VarMaskClasses: array[0..15] of TClass = (
    TGocciaExportVariableDeclaration,
    TGocciaExportDestructuringDeclaration,
    TGocciaVariableDeclaration,
    TGocciaFunctionDeclaration,
    TGocciaExportFunctionDeclaration,
    TGocciaDestructuringDeclaration,
    TGocciaBlockStatement,
    TGocciaIfStatement,
    TGocciaForOfStatement,
    TGocciaForInStatement,
    TGocciaForStatement,
    TGocciaWhileStatement,
    TGocciaDoWhileStatement,
    TGocciaWithStatement,
    TGocciaTryStatement,
    TGocciaSwitchStatement);

procedure CollectOwnVarBindingNames(const ANode: TGocciaASTNode;
  const ANames: TUnicodeStringList);

  procedure CollectLoopBinding(const APattern: TGocciaDestructuringPattern;
    const AName: string);
  begin
    if Assigned(APattern) then
      CollectPatternBindingNames(APattern, ANames, True)
    else
      AddBindingName(ANames, AName, True);
  end;

var
  VarMask: Cardinal;
begin
  VarMask := ClassMaskOf(VarMaskCache, VarMaskClasses, ANode);
  if (VarMask and Cardinal(4)) <> 0 then
  begin
    if TGocciaVariableDeclaration(ANode).IsVar then
      CollectVariableDeclarationBindingNames(TGocciaVariableDeclaration(ANode),
        ANames, True);
  end
  else if (VarMask and Cardinal(32)) <> 0 then
  begin
    if TGocciaDestructuringDeclaration(ANode).IsVar then
      CollectPatternBindingNames(TGocciaDestructuringDeclaration(ANode).Pattern,
        ANames, True);
  end
  else if (VarMask and Cardinal(256)) <> 0 then
  begin
    if TGocciaForOfStatement(ANode).IsVar then
      CollectLoopBinding(TGocciaForOfStatement(ANode).BindingPattern,
        TGocciaForOfStatement(ANode).BindingName);
  end
  else if (VarMask and Cardinal(512)) <> 0 then
  begin
    if TGocciaForInStatement(ANode).IsVar then
      CollectLoopBinding(TGocciaForInStatement(ANode).BindingPattern,
        TGocciaForInStatement(ANode).BindingName);
  end
  else if (VarMask and Cardinal(1024)) <> 0 then
    CollectOwnVarBindingNames(TGocciaForStatement(ANode).Init, ANames);
end;

procedure CollectVarBindingNamesFromNodeInternal(const ANode: TGocciaASTNode;
  const ANames: TUnicodeStringList;
  const AMode: TGocciaVarBindingNameCollectionMode;
  const AAtVarScopedLevel: Boolean);
var
  Block: TGocciaBlockStatement;
  IfStmt: TGocciaIfStatement;
  ForStmt: TGocciaForStatement;
  WhileStmt: TGocciaWhileStatement;
  DoWhileStmt: TGocciaDoWhileStatement;
  WithStmt: TGocciaWithStatement;
  TryStmt: TGocciaTryStatement;
  SwitchStmt: TGocciaSwitchStatement;
  ExportDestructDecl: TGocciaExportDestructuringDeclaration;
  ExportVarDecl: TGocciaExportVariableDeclaration;
  I, J: Integer;
  VarMask: Cardinal;
begin
  if not Assigned(ANode) then
    Exit;
    VarMask := ClassMaskOf(VarMaskCache, VarMaskClasses, ANode);

  if ((VarMask and Cardinal(1)) <> 0) then
  begin
    ExportVarDecl := TGocciaExportVariableDeclaration(ANode);
    CollectVarBindingNamesFromNodeInternal(ExportVarDecl.Declaration, ANames,
      AMode, AAtVarScopedLevel);
  end
  else if ((VarMask and Cardinal(2)) <> 0) then
  begin
    ExportDestructDecl := TGocciaExportDestructuringDeclaration(ANode);
    CollectVarBindingNamesFromNodeInternal(ExportDestructDecl.Declaration,
      ANames, AMode, AAtVarScopedLevel);
  end
  else if ((VarMask and Cardinal(4)) <> 0) then
    CollectOwnVarBindingNames(ANode, ANames)
  else if (((VarMask and Cardinal(8)) <> 0)) and
          (AAtVarScopedLevel or
          ((AMode = vbnNonStrictScriptCompatibility) and
          not TGocciaFunctionDeclaration(ANode).FunctionExpression.IsAsync and
          not TGocciaFunctionDeclaration(ANode).FunctionExpression.IsGenerator)) then
    AddBindingName(ANames, TGocciaFunctionDeclaration(ANode).Name, True)
  else if (((VarMask and Cardinal(16)) <> 0)) and
          (AAtVarScopedLevel or
          ((AMode = vbnNonStrictScriptCompatibility) and
          not TGocciaExportFunctionDeclaration(ANode).Declaration.FunctionExpression.IsAsync and
          not TGocciaExportFunctionDeclaration(ANode).Declaration.FunctionExpression.IsGenerator)) then
    AddBindingName(ANames,
      TGocciaExportFunctionDeclaration(ANode).Declaration.Name, True)
  else if ((VarMask and Cardinal(32)) <> 0) then
    CollectOwnVarBindingNames(ANode, ANames)
  else if ((VarMask and Cardinal(64)) <> 0) then
  begin
    Block := TGocciaBlockStatement(ANode);
    for I := 0 to Block.NodeCount - 1 do
      CollectVarBindingNamesFromNodeInternal(Block.Nodes[I], ANames,
        AMode, False);
  end
  else if ((VarMask and Cardinal(128)) <> 0) then
  begin
    IfStmt := TGocciaIfStatement(ANode);
    CollectVarBindingNamesFromNodeInternal(IfStmt.Consequent, ANames,
      AMode, False);
    CollectVarBindingNamesFromNodeInternal(IfStmt.Alternate, ANames,
      AMode, False);
  end
  else if ((VarMask and Cardinal(256)) <> 0) then
  begin
    CollectOwnVarBindingNames(ANode, ANames);
    CollectVarBindingNamesFromNodeInternal(TGocciaForOfStatement(ANode).Body,
      ANames, AMode, False);
  end
  else if ((VarMask and Cardinal(512)) <> 0) then
  begin
    CollectOwnVarBindingNames(ANode, ANames);
    CollectVarBindingNamesFromNodeInternal(TGocciaForInStatement(ANode).Body,
      ANames, AMode, False);
  end
  else if ((VarMask and Cardinal(1024)) <> 0) then
  begin
    ForStmt := TGocciaForStatement(ANode);
    if Assigned(ForStmt.Init) then
      CollectVarBindingNamesFromNodeInternal(ForStmt.Init, ANames,
        AMode, AAtVarScopedLevel);
    CollectVarBindingNamesFromNodeInternal(ForStmt.Body, ANames,
      AMode, False);
  end
  else if ((VarMask and Cardinal(2048)) <> 0) then
  begin
    WhileStmt := TGocciaWhileStatement(ANode);
    CollectVarBindingNamesFromNodeInternal(WhileStmt.Body, ANames,
      AMode, False);
  end
  else if ((VarMask and Cardinal(4096)) <> 0) then
  begin
    DoWhileStmt := TGocciaDoWhileStatement(ANode);
    CollectVarBindingNamesFromNodeInternal(DoWhileStmt.Body, ANames,
      AMode, False);
  end
  else if ((VarMask and Cardinal(8192)) <> 0) then
  begin
    WithStmt := TGocciaWithStatement(ANode);
    CollectVarBindingNamesFromNodeInternal(WithStmt.Body, ANames,
      AMode, False);
  end
  else if ((VarMask and Cardinal(16384)) <> 0) then
  begin
    TryStmt := TGocciaTryStatement(ANode);
    CollectVarBindingNamesFromNodeInternal(TryStmt.Block, ANames,
      AMode, False);
    CollectVarBindingNamesFromNodeInternal(TryStmt.CatchBlock, ANames,
      AMode, False);
    CollectVarBindingNamesFromNodeInternal(TryStmt.FinallyBlock, ANames,
      AMode, False);
  end
  else if ((VarMask and Cardinal(32768)) <> 0) then
  begin
    SwitchStmt := TGocciaSwitchStatement(ANode);
    for I := 0 to SwitchStmt.Cases.Count - 1 do
      for J := 0 to SwitchStmt.Cases[I].Consequent.Count - 1 do
        CollectVarBindingNamesFromNodeInternal(
          SwitchStmt.Cases[I].Consequent[J], ANames,
          AMode, False);
  end;
end;

procedure CollectVarBindingNamesFromNode(const ANode: TGocciaASTNode;
  const ANames: TUnicodeStringList;
  const AMode: TGocciaVarBindingNameCollectionMode = vbnStandard);
begin
  CollectVarBindingNamesFromNodeInternal(ANode, ANames, AMode, True);
end;

procedure CollectVarBindingNamesFromStatements(
  const AStatements: TObjectList<TGocciaStatement>;
  const ANames: TUnicodeStringList;
  const AMode: TGocciaVarBindingNameCollectionMode = vbnStandard);
var
  I: Integer;
begin
  if not Assigned(AStatements) then
    Exit;
  for I := 0 to AStatements.Count - 1 do
    CollectVarBindingNamesFromNodeInternal(AStatements[I], ANames, AMode,
      True);
end;

procedure CollectVarBindingNamesFromNodes(
  const ANodes: TObjectList<TGocciaASTNode>;
  const ANames: TUnicodeStringList;
  const AMode: TGocciaVarBindingNameCollectionMode = vbnStandard);
var
  I: Integer;
begin
  if not Assigned(ANodes) then
    Exit;
  for I := 0 to ANodes.Count - 1 do
    CollectVarBindingNamesFromNodeInternal(ANodes[I], ANames, AMode, True);
end;

threadvar   { per thread: each one fills its own, so none reads a half-written entry }
  { thread-owned: what holds of a Pascal class, whichever engine asks }
  LexMaskCache: TClassMaskCache;
const
  LexMaskClasses: array[0..10] of TClass = (
    TGocciaVariableDeclaration,
    TGocciaExportVariableDeclaration,
    TGocciaDestructuringDeclaration,
    TGocciaExportDestructuringDeclaration,
    TGocciaExportClassDeclaration,
    TGocciaImportDeclaration,
    TGocciaExportDefaultDeclaration,
    TGocciaUsingDeclaration,
    TGocciaClassDeclaration,
    TGocciaEnumDeclaration,
    TGocciaExportEnumDeclaration);

{ the import case in a procedure of its own: its managed pair would otherwise be initialized and finalized on
  every call, whatever the node }
procedure CollectImportBindingNames(const AImportDecl: TGocciaImportDeclaration;
  const ANames: TUnicodeStringList);
var
  ImportPair: TStringStringMap.TKeyValuePair;
begin
  AddBindingName(ANames, AImportDecl.NamespaceName, False);
  for ImportPair in AImportDecl.Imports do
    AddBindingName(ANames, ImportPair.Key, False);
  // The import map retains one entry when two specifiers bind one name.
  AddBindingName(ANames, AImportDecl.DuplicateBinding, False);
end;

procedure CollectLexicallyDeclaredNames(const ANode: TGocciaASTNode;
  const ANames: TUnicodeStringList);
var
  VarDecl: TGocciaVariableDeclaration;
  DefaultDecl: TGocciaExportDefaultDeclaration;
  I: Integer;
  LexMask: Cardinal;
begin
  VarDecl := nil;
  LexMask := ClassMaskOf(LexMaskCache, LexMaskClasses, ANode);
  if ((LexMask and Cardinal(1)) <> 0) then
    VarDecl := TGocciaVariableDeclaration(ANode)
  else if ((LexMask and Cardinal(2)) <> 0) then
    VarDecl := TGocciaExportVariableDeclaration(ANode).Declaration;
  if Assigned(VarDecl) then
  begin
    if not VarDecl.IsVar then
      CollectVariableDeclarationBindingNames(VarDecl, ANames);
  end
  else if ((LexMask and Cardinal(4)) <> 0) then
  begin
    if not TGocciaDestructuringDeclaration(ANode).IsVar then
      CollectPatternBindingNames(
        TGocciaDestructuringDeclaration(ANode).Pattern, ANames);
  end
  else if ((LexMask and Cardinal(8)) <> 0) then
    CollectLexicallyDeclaredNames(
      TGocciaExportDestructuringDeclaration(ANode).Declaration, ANames)
  else if ((LexMask and Cardinal(16)) <> 0) then
    CollectLexicallyDeclaredNames(
      TGocciaExportClassDeclaration(ANode).Declaration, ANames)
  else if ((LexMask and Cardinal(32)) <> 0) then
    CollectImportBindingNames(TGocciaImportDeclaration(ANode), ANames)
  else if ((LexMask and Cardinal(64)) <> 0) then
  begin
    DefaultDecl := TGocciaExportDefaultDeclaration(ANode);
    if DefaultDecl.IsDirectDeclaration and
       (DefaultDecl.LocalName <> GOCCIA_DEFAULT_EXPORT_BINDING) then
      AddBindingName(ANames, DefaultDecl.LocalName, False);
  end
  else if ((LexMask and Cardinal(128)) <> 0) then
  begin
    for I := 0 to High(TGocciaUsingDeclaration(ANode).Variables) do
      CollectVariableInfoBindingNames(
        TGocciaUsingDeclaration(ANode).Variables[I], ANames);
  end
  else if ((LexMask and Cardinal(256)) <> 0) then
    AddBindingName(ANames,
      TGocciaClassDeclaration(ANode).ClassDefinition.Name, False)
  else if ((LexMask and Cardinal(512)) <> 0) then
    AddBindingName(ANames, TGocciaEnumDeclaration(ANode).Name, False)
  else if ((LexMask and Cardinal(1024)) <> 0) then
    AddBindingName(ANames,
      TGocciaExportEnumDeclaration(ANode).Declaration.Name, False);
end;

{ CollectVarBindingNamesFromNodeInternal's walk in its standard mode, for the
  first binding of AName (the list it fills holds each name once); a function
  declaration is reported at its start, as V8 reports it }
function FindVarBindingNameOffset(const ANode: TGocciaASTNode;
  const AName: string; const AAtVarScopedLevel: Boolean): Integer;
var
  Remaining, I, J: Integer;
  Fn: TGocciaFunctionDeclaration;
  ForOf: TGocciaForOfStatement;
  ForIn: TGocciaForInStatement;
  SwitchStmt: TGocciaSwitchStatement;

  function Child(const ANode: TGocciaASTNode;
    const AAtLevel: Boolean = False): Integer;
  begin
    Result := FindVarBindingNameOffset(ANode, AName, AAtLevel);
  end;

begin
  Result := 0;
  Remaining := 0;
  if not Assigned(ANode) then
    Exit;
  Fn := nil;
  if ANode is TGocciaFunctionDeclaration then
    Fn := TGocciaFunctionDeclaration(ANode)
  else if ANode is TGocciaExportFunctionDeclaration then
    Fn := TGocciaExportFunctionDeclaration(ANode).Declaration;
  if ANode is TGocciaExportVariableDeclaration then
    Result := Child(TGocciaExportVariableDeclaration(ANode).Declaration,
      AAtVarScopedLevel)
  else if ANode is TGocciaExportDestructuringDeclaration then
    Result := Child(TGocciaExportDestructuringDeclaration(ANode).Declaration,
      AAtVarScopedLevel)
  else if ANode is TGocciaVariableDeclaration then
  begin
    if TGocciaVariableDeclaration(ANode).IsVar then
      Result := FindVariableBindingNameOffset(
        TGocciaVariableDeclaration(ANode).Variables, AName, Remaining);
  end
  else if Assigned(Fn) then
  begin
    if AAtVarScopedLevel and (Fn.Name = AName) and
       Assigned(Fn.FunctionExpression) then
      Result := Fn.Span.StartOffset;
  end
  else if ANode is TGocciaDestructuringDeclaration then
  begin
    if TGocciaDestructuringDeclaration(ANode).IsVar then
      Result := PatternBindingNameOffset(
        TGocciaDestructuringDeclaration(ANode).Pattern, AName);
  end
  else if ANode is TGocciaBlockStatement then
  begin
    for I := 0 to TGocciaBlockStatement(ANode).NodeCount - 1 do
    begin
      Result := Child(TGocciaBlockStatement(ANode).Nodes[I]);
      if Result > 0 then
        Exit;
    end;
  end
  else if ANode is TGocciaIfStatement then
  begin
    Result := Child(TGocciaIfStatement(ANode).Consequent);
    if Result = 0 then
      Result := Child(TGocciaIfStatement(ANode).Alternate);
  end
  else if ANode is TGocciaForOfStatement then
  begin
    ForOf := TGocciaForOfStatement(ANode);
    if ForOf.IsVar then
    begin
      if Assigned(ForOf.BindingPattern) then
        Result := PatternBindingNameOffset(ForOf.BindingPattern, AName)
      else if ForOf.BindingName = AName then
        Result := ForOf.BindingNameOffset;
    end;
    if Result = 0 then
      Result := Child(ForOf.Body);
  end
  else if ANode is TGocciaForInStatement then
  begin
    ForIn := TGocciaForInStatement(ANode);
    if ForIn.IsVar then
    begin
      if Assigned(ForIn.BindingPattern) then
        Result := PatternBindingNameOffset(ForIn.BindingPattern, AName)
      else if ForIn.BindingName = AName then
        Result := ForIn.BindingNameOffset;
    end;
    if Result = 0 then
      Result := Child(ForIn.Body);
  end
  else if ANode is TGocciaForStatement then
  begin
    Result := Child(TGocciaForStatement(ANode).Init, AAtVarScopedLevel);
    if Result = 0 then
      Result := Child(TGocciaForStatement(ANode).Body);
  end
  else if ANode is TGocciaWhileStatement then
    Result := Child(TGocciaWhileStatement(ANode).Body)
  else if ANode is TGocciaDoWhileStatement then
    Result := Child(TGocciaDoWhileStatement(ANode).Body)
  else if ANode is TGocciaWithStatement then
    Result := Child(TGocciaWithStatement(ANode).Body)
  else if ANode is TGocciaTryStatement then
  begin
    Result := Child(TGocciaTryStatement(ANode).Block);
    if Result = 0 then
      Result := Child(TGocciaTryStatement(ANode).CatchBlock);
    if Result = 0 then
      Result := Child(TGocciaTryStatement(ANode).FinallyBlock);
  end
  else if ANode is TGocciaSwitchStatement then
  begin
    SwitchStmt := TGocciaSwitchStatement(ANode);
    for I := 0 to SwitchStmt.Cases.Count - 1 do
      for J := 0 to SwitchStmt.Cases[I].Consequent.Count - 1 do
      begin
        Result := Child(SwitchStmt.Cases[I].Consequent[J]);
        if Result > 0 then
          Exit;
      end;
  end;
end;

function VarBindingNameOffset(const ANode: TGocciaASTNode;
  const AName: string): Integer;
begin
  Result := FindVarBindingNameOffset(ANode, AName, True);
end;

{ CollectLexicallyDeclaredNames's walk }
function LexicalBindingNameOffset(const ANode: TGocciaASTNode;
  const AName: string; const AOccurrence: Integer): Integer;
var
  Remaining: Integer;
  VarDecl: TGocciaVariableDeclaration;
  DefaultDecl: TGocciaExportDefaultDeclaration;
begin
  Result := 0;
  Remaining := AOccurrence;
  VarDecl := nil;
  if ANode is TGocciaVariableDeclaration then
    VarDecl := TGocciaVariableDeclaration(ANode)
  else if ANode is TGocciaExportVariableDeclaration then
    VarDecl := TGocciaExportVariableDeclaration(ANode).Declaration;
  if Assigned(VarDecl) then
  begin
    if not VarDecl.IsVar then
      Result := FindVariableBindingNameOffset(VarDecl.Variables, AName,
        Remaining);
  end
  else if ANode is TGocciaDestructuringDeclaration then
  begin
    if not TGocciaDestructuringDeclaration(ANode).IsVar then
      Result := PatternBindingNameOffset(
        TGocciaDestructuringDeclaration(ANode).Pattern, AName, AOccurrence);
  end
  else if ANode is TGocciaExportDestructuringDeclaration then
    Result := LexicalBindingNameOffset(
      TGocciaExportDestructuringDeclaration(ANode).Declaration, AName,
      AOccurrence)
  else if ANode is TGocciaExportClassDeclaration then
    { V8 reports a class or a function declaration at its start, not at its
      name: so does this, at the declaration after `export` }
    Result := TGocciaExportClassDeclaration(ANode).Declaration.Span.StartOffset
  else if ANode is TGocciaImportDeclaration then
    { its specifiers, in source order, are every binding it makes }
    Result := TGocciaImportDeclaration(ANode).SpecifierOffset(AName,
      AOccurrence + 1)
  else if ANode is TGocciaExportDefaultDeclaration then
  begin
    DefaultDecl := TGocciaExportDefaultDeclaration(ANode);
    if DefaultDecl.IsDirectDeclaration and (DefaultDecl.LocalName = AName) and
       Assigned(DefaultDecl.Expression) then
      Result := DefaultDecl.Expression.Span.StartOffset;
  end
  else if ANode is TGocciaUsingDeclaration then
    Result := FindVariableBindingNameOffset(
      TGocciaUsingDeclaration(ANode).Variables, AName, Remaining)
  else if ANode is TGocciaEnumDeclaration then
    Result := TGocciaEnumDeclaration(ANode).NameOffset
  else if ANode is TGocciaExportEnumDeclaration then
    Result := TGocciaExportEnumDeclaration(ANode).Declaration.NameOffset
  else if ANode is TGocciaExportFunctionDeclaration then
    Result := TGocciaExportFunctionDeclaration(ANode).Declaration.Span.StartOffset;
  { a class or function declaration: 0, its own start }
  if Result < 0 then
    Result := 0;
end;

initialization
  {$I Goccia.AST.BindingPatterns.ThreadState.inc}

end.
