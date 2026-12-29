unit Goccia.AST.Statements;

{$I Goccia.inc}

interface

uses
  Classes,
  Generics.Collections,

  Goccia.AST.Expressions,
  Goccia.AST.Node,
  Goccia.Modules.Phases,
  Goccia.OrderedStringMap,
  Goccia.SourceSpan;

const
  GOCCIA_DEFAULT_EXPORT_BINDING = '*default*';

type
  TGocciaVariableInfo = record
    Name: string;
    Pattern: TGocciaDestructuringPattern;
    Initializer: TGocciaExpression;
    HasInitializer: Boolean;
    IsPattern: Boolean;
    NameOffset: Integer;
    TypeAnnotation: string;
    { Where the annotation is, when the parse records it. }
    TypeRanges: TGocciaTypeRangeArray;
  end;
  TGocciaExpressionStatement = class(TGocciaStatement)
  private
    FExpression: TGocciaExpression;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AExpression: TGocciaExpression; const ASpan: TGocciaSourceSpan);
    property Expression: TGocciaExpression read FExpression;
  end;

  TGocciaVariableDeclaration = class(TGocciaStatement)
  private
    FVariables: TArray<TGocciaVariableInfo>;
    FIsConst: Boolean;
    FIsVar: Boolean;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AVariables: TArray<TGocciaVariableInfo>;
      const AIsConst: Boolean; const ASpan: TGocciaSourceSpan;
      const AIsVar: Boolean = False);
    property Variables: TArray<TGocciaVariableInfo> read FVariables;
    property IsConst: Boolean read FIsConst;
    property IsVar: Boolean read FIsVar;
  end;

  TGocciaFunctionDeclaration = class(TGocciaStatement)
  private
    FName: string;
    FFunctionExpression: TGocciaFunctionExpression;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AName: string;
      const AFunctionExpression: TGocciaFunctionExpression;
      const ASpan: TGocciaSourceSpan);
    property Name: string read FName;
    property FunctionExpression: TGocciaFunctionExpression read FFunctionExpression;
  end;

  TGocciaDestructuringDeclaration = class(TGocciaStatement)
  private
    FPattern: TGocciaDestructuringPattern;
    FInitializer: TGocciaExpression;
    FIsConst: Boolean;
    FIsVar: Boolean;
    FTypeAnnotation: string;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const APattern: TGocciaDestructuringPattern; const AInitializer: TGocciaExpression; const AIsConst: Boolean; const ASpan: TGocciaSourceSpan; const AIsVar: Boolean = False);
    property Pattern: TGocciaDestructuringPattern read FPattern;
    property Initializer: TGocciaExpression read FInitializer;
    property IsConst: Boolean read FIsConst;
    property IsVar: Boolean read FIsVar;
    property TypeAnnotation: string read FTypeAnnotation write FTypeAnnotation;
  end;

  TGocciaBlockStatement = class(TGocciaStatement)
  protected
    // nil for a block with no statements until something asks for Nodes: an
    // empty `{}` then costs no list, which is most of what it costs to parse
    // and free (#3938). Protected for the test that checks it stays nil.
    FNodes: TObjectList<TGocciaASTNode>;
  private
    function GetNodes: TObjectList<TGocciaASTNode>; inline;
    procedure CreateNodes;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    // ANodes may be nil for a block with no statements.
    constructor Create(const ANodes: TObjectList<TGocciaASTNode>;
      const ASpan: TGocciaSourceSpan);
    destructor Destroy; override;
    // How many statements the block holds, without creating the list of an
    // empty block. A reader that walks every statement asks this first.
    function NodeCount: Integer; inline;
    property Nodes: TObjectList<TGocciaASTNode> read GetNodes;
  end;

  { A function body the parser skipped for a host that compiles it when the
    function is first called, as SetFunctionBodySkipper in Goccia.Parser
    describes: an empty block standing for the braces, with the host's id
    for the function. }
  TGocciaLazyFunctionBody = class(TGocciaBlockStatement)
  private
    FLazyId: Integer;
  public
    constructor Create(const ALazyId: Integer; const ASpan: TGocciaSourceSpan);
    property LazyId: Integer read FLazyId;
  end;

  TGocciaIfStatement = class(TGocciaStatement)
  private
    FCondition: TGocciaExpression;
    FConsequent: TGocciaStatement;
    FAlternate: TGocciaStatement;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ACondition: TGocciaExpression;
      const AConsequent, AAlternate: TGocciaStatement; const ASpan: TGocciaSourceSpan);
    property Condition: TGocciaExpression read FCondition;
    property Consequent: TGocciaStatement read FConsequent;
    property Alternate: TGocciaStatement read FAlternate;
  end;

  TGocciaForStatement = class(TGocciaStatement)
  private
    FInit: TGocciaStatement;  // Can be variable declaration or expression statement
    FCondition: TGocciaExpression;  // Loop condition
    FUpdate: TGocciaExpression;     // Update expression
    FBody: TGocciaStatement;        // Loop body
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AInit: TGocciaStatement; const ACondition: TGocciaExpression;
      const AUpdate: TGocciaExpression; const ABody: TGocciaStatement; const ASpan: TGocciaSourceSpan);
    property Init: TGocciaStatement read FInit;
    property Condition: TGocciaExpression read FCondition;
    property Update: TGocciaExpression read FUpdate;
    property Body: TGocciaStatement read FBody;
  end;

  TGocciaWhileStatement = class(TGocciaStatement)
  private
    FCondition: TGocciaExpression;  // Loop condition
    FBody: TGocciaStatement;        // Loop body
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ACondition: TGocciaExpression; const ABody: TGocciaStatement; const ASpan: TGocciaSourceSpan);
    property Condition: TGocciaExpression read FCondition;
    property Body: TGocciaStatement read FBody;
  end;

  TGocciaDoWhileStatement = class(TGocciaStatement)
  private
    FBody: TGocciaStatement;        // Loop body (executed first)
    FCondition: TGocciaExpression;  // Loop condition (checked after body)
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ABody: TGocciaStatement; const ACondition: TGocciaExpression; const ASpan: TGocciaSourceSpan);
    property Body: TGocciaStatement read FBody;
    property Condition: TGocciaExpression read FCondition;
  end;

  TGocciaWithStatement = class(TGocciaStatement)
  private
    FObjectExpression: TGocciaExpression;
    FBody: TGocciaStatement;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AObjectExpression: TGocciaExpression;
      const ABody: TGocciaStatement; const ASpan: TGocciaSourceSpan);
    property ObjectExpression: TGocciaExpression read FObjectExpression;
    property Body: TGocciaStatement read FBody;
  end;

  TGocciaForOfStatement = class(TGocciaStatement)
  private
    FIsConst: Boolean;
    FIsVar: Boolean;
    FBindingNameOffset: Integer;
    FBindingName: string;
    FBindingPattern: TGocciaDestructuringPattern;
    FAssignmentTarget: TGocciaDestructuringPattern;
    FMatchPattern: TGocciaMatchPattern;
    FIterable: TGocciaExpression;
    FBody: TGocciaStatement;
    FIsUsing: Boolean;
    FIsAwaitUsing: Boolean;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AIsConst: Boolean; const ABindingName: string;
      const ABindingPattern: TGocciaDestructuringPattern; const AIterable: TGocciaExpression;
      const ABody: TGocciaStatement; const ASpan: TGocciaSourceSpan;
      const AMatchPattern: TGocciaMatchPattern = nil;
      const AAssignmentTarget: TGocciaDestructuringPattern = nil;
      const AIsUsing: Boolean = False;
      const AIsAwaitUsing: Boolean = False);
    property IsConst: Boolean read FIsConst;
    property IsVar: Boolean read FIsVar write FIsVar;
    property BindingName: string read FBindingName;
    property BindingNameOffset: Integer read FBindingNameOffset write FBindingNameOffset;
    property BindingPattern: TGocciaDestructuringPattern read FBindingPattern;
    property AssignmentTarget: TGocciaDestructuringPattern read FAssignmentTarget;
    property MatchPattern: TGocciaMatchPattern read FMatchPattern;
    property Iterable: TGocciaExpression read FIterable;
    property Body: TGocciaStatement read FBody;
    property IsUsing: Boolean read FIsUsing;
    property IsAwaitUsing: Boolean read FIsAwaitUsing;
  end;

  TGocciaForInStatement = class(TGocciaStatement)
  private
    FIsConst: Boolean;
    FIsVar: Boolean;
    FBindingNameOffset: Integer;
    FBindingName: string;
    FBindingPattern: TGocciaDestructuringPattern;
    FAssignmentTarget: TGocciaDestructuringPattern;
    FObjectExpression: TGocciaExpression;
    FBody: TGocciaStatement;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AIsConst: Boolean; const ABindingName: string;
      const ABindingPattern: TGocciaDestructuringPattern;
      const AObjectExpression: TGocciaExpression; const ABody: TGocciaStatement;
      const ASpan: TGocciaSourceSpan;
      const AAssignmentTarget: TGocciaDestructuringPattern = nil);
    property IsConst: Boolean read FIsConst;
    property IsVar: Boolean read FIsVar write FIsVar;
    property BindingName: string read FBindingName;
    property BindingNameOffset: Integer read FBindingNameOffset write FBindingNameOffset;
    property BindingPattern: TGocciaDestructuringPattern read FBindingPattern;
    property AssignmentTarget: TGocciaDestructuringPattern read FAssignmentTarget;
    property ObjectExpression: TGocciaExpression read FObjectExpression;
    property Body: TGocciaStatement read FBody;
  end;

  TGocciaForAwaitOfStatement = class(TGocciaForOfStatement)
  public
  end;

  TGocciaReturnStatement = class(TGocciaStatement)
  private
    FValue: TGocciaExpression;
    FHasExpression: Boolean;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AValue: TGocciaExpression; const ASpan: TGocciaSourceSpan);
    property HasExpression: Boolean read FHasExpression;
    property Value: TGocciaExpression read FValue;
  end;

  TGocciaThrowStatement = class(TGocciaStatement)
  private
    FValue: TGocciaExpression;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AValue: TGocciaExpression; const ASpan: TGocciaSourceSpan);
    property Value: TGocciaExpression read FValue;
  end;

  TGocciaTryStatement = class(TGocciaStatement)
  private
    FBlock: TGocciaBlockStatement;
    FCatchParam: string;
    FCatchBlock: TGocciaBlockStatement;
    FFinallyBlock: TGocciaBlockStatement;
    FCatchParamType: string;
    FCatchParamTypeRanges: TGocciaTypeRangeArray;
    FCatchParamLine: Integer;
    FCatchParamColumn: Integer;
    FCatchPattern: TGocciaMatchPattern;
    FCatchBindingPattern: TGocciaDestructuringPattern;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ABlock: TGocciaBlockStatement; const ACatchParam: string;
      const ACatchBlock, AFinallyBlock: TGocciaBlockStatement; const ASpan: TGocciaSourceSpan;
      const ACatchPattern: TGocciaMatchPattern = nil;
      const ACatchBindingPattern: TGocciaDestructuringPattern = nil);
    property Block: TGocciaBlockStatement read FBlock;
    property CatchParam: string read FCatchParam;
    property CatchBlock: TGocciaBlockStatement read FCatchBlock;
    property FinallyBlock: TGocciaBlockStatement read FFinallyBlock;
    property CatchParamType: string read FCatchParamType write FCatchParamType;
    property CatchParamTypeRanges: TGocciaTypeRangeArray
      read FCatchParamTypeRanges write FCatchParamTypeRanges;
    // Where a simple catch parameter's name is (0 when there is none)
    property CatchParamLine: Integer read FCatchParamLine write FCatchParamLine;
    property CatchParamColumn: Integer read FCatchParamColumn write FCatchParamColumn;
    property CatchPattern: TGocciaMatchPattern read FCatchPattern;
    property CatchBindingPattern: TGocciaDestructuringPattern read FCatchBindingPattern;
  end;

  // Is this not a statement?
  TGocciaClassMethod = class(TGocciaExpression)
  private
    FName: string;
    FParameters: TGocciaParameterArray;
    FBody: TGocciaASTNode;
    FIsStatic: Boolean;
    FIsAsync: Boolean;
    FIsGenerator: Boolean;
    FReturnType: string;
    FGenericParams: string;
    FSourceRange: TGocciaLazySourceText;
    FDirectEvalUsage: TGocciaDirectEvalUsage;
    function GetSourceText: string;
    procedure SetSourceText(const AValue: string);
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AName: string; const AParameters: TGocciaParameterArray;
      const ABody: TGocciaASTNode; const AIsStatic: Boolean; const ASpan: TGocciaSourceSpan);
    property Name: string read FName write FName;
    property Parameters: TGocciaParameterArray read FParameters;
    property Body: TGocciaASTNode read FBody;
    property IsStatic: Boolean read FIsStatic;
    property IsAsync: Boolean read FIsAsync write FIsAsync;
    property IsGenerator: Boolean read FIsGenerator write FIsGenerator;
    property ReturnType: string read FReturnType write FReturnType;
    property GenericParams: string read FGenericParams write FGenericParams;
    property SourceText: string read GetSourceText write SetSourceText;
    property SourceRange: TGocciaLazySourceText read FSourceRange write FSourceRange;
    property DirectEvalUsage: TGocciaDirectEvalUsage read FDirectEvalUsage
      write FDirectEvalUsage;
  end;

  TGocciaClassMethodMap = TOrderedStringMap<TGocciaClassMethod>;

  TGocciaComputedGetterEntry = record
    KeyExpression: TGocciaExpression;
    GetterExpression: TGocciaGetterExpression;
  end;

  TGocciaComputedSetterEntry = record
    KeyExpression: TGocciaExpression;
    SetterExpression: TGocciaSetterExpression;
  end;

  TGocciaComputedGetterEntryArray = array of TGocciaComputedGetterEntry;
  TGocciaComputedSetterEntryArray = array of TGocciaComputedSetterEntry;

  TGocciaComputedStaticAccessorEntry = TGocciaComputedGetterEntry;

  // TC39 proposal-decorators: class element kinds
  TGocciaClassElementKind = (
    cekMethod,
    cekGetter,
    cekSetter,
    cekField,
    cekAccessor,
    cekStaticBlock
  );

  // TC39 proposal-decorators: unified class element with optional decorators
  TGocciaClassElement = record
    Kind: TGocciaClassElementKind;
    Name: string;
    IsStatic: Boolean;
    IsPrivate: Boolean;
    IsComputed: Boolean;
    IsAsync: Boolean;
    IsGenerator: Boolean;
    ComputedKeyExpression: TGocciaExpression;
    Decorators: TGocciaDecoratorList;
    MethodNode: TGocciaClassMethod;
    GetterNode: TGocciaGetterExpression;
    SetterNode: TGocciaSetterExpression;
    FieldInitializer: TGocciaExpression;
    StaticBlockBody: TGocciaBlockStatement;
    TypeAnnotation: string;
    { cekAccessor only: the private name that holds the value. A private
      auto-accessor stores it under its own name; a public one under a name
      no source text can spell (see TGocciaParser.AutoAccessorStorageName). }
    AccessorStorageName: string;
    { The member's extent in the parsed text, from its first decorator to its
      last token. Equal offsets mean the parser did not record one. }
    StartOffset: Integer;
    EndOffset: Integer;
    { Where the static key is, for a member that is not computed; its kind
      says what the key is. The parser keeps the name as a string. }
    Key: TGocciaASTPartRange;
    { A field's type annotation, when the parse records it. }
    TypeRanges: TGocciaTypeRangeArray;
  end;

  { A class member that defines nothing: an overload signature, or an abstract
    member without a body or a value. What the parser read of it as an
    expression is kept, never to run, for the early errors that the compiler
    finds in it. Key is a computed name's, nil for another. Header has the
    parameters and an empty body, nil when no parameter holds an expression. }
  TGocciaErasedClassMember = record
    Decorators: TGocciaDecoratorList;
    Key: TGocciaExpression;
    Header: TGocciaFunctionExpression;
    IsConstructor: Boolean;
  end;

  TGocciaErasedClassMemberArray = array of TGocciaErasedClassMember;

  TGocciaFieldOrderEntry = record
    Name: string;
    IsPrivate: Boolean;
    IsComputed: Boolean;
    ElementIndex: Integer;
    ComputedKeyExpression: TGocciaExpression;
    FieldInitializer: TGocciaExpression;
    { The entry stores an auto-accessor's value; ElementIndex names the
      accessor, whose own name is the one its initializer is named after. }
    IsAutoAccessorStorage: Boolean;
    { As TGocciaClassElement.StartOffset and EndOffset, for a field the
      element array does not hold (ElementIndex < 0). }
    StartOffset: Integer;
    EndOffset: Integer;
    Key: TGocciaASTPartRange;
    TypeRanges: TGocciaTypeRangeArray;
  end;

  TGocciaClassElementArray = array of TGocciaClassElement;
  TGocciaFieldOrderEntryArray = array of TGocciaFieldOrderEntry;

  // Shared class definition structure
  TGocciaClassDefinition = class(TGocciaASTObject)
    function GetSourceText: string;
    procedure SetSourceText(const AValue: string);
  public
    FName: string;
    FSuperClass: string;
    FSuperClassExpression: TGocciaExpression;
    FMethods: TGocciaClassMethodMap;
    FStaticMethods: TGocciaClassMethodMap;
    FGetters: TGocciaGetterExpressionMap;
    FSetters: TGocciaSetterExpressionMap;
    FStaticGetters: TGocciaGetterExpressionMap;
    FStaticSetters: TGocciaSetterExpressionMap;
    FComputedStaticGetters: TGocciaComputedGetterEntryArray;
    FComputedStaticSetters: TGocciaComputedSetterEntryArray;
    FComputedInstanceGetters: TGocciaComputedGetterEntryArray;
    FComputedInstanceSetters: TGocciaComputedSetterEntryArray;
    FStaticProperties: TGocciaExpressionMap;
    FInstanceProperties: TGocciaExpressionMap;
    FPrivateInstanceProperties: TGocciaExpressionMap;
    FPrivateStaticProperties: TGocciaExpressionMap;
    FPrivateMethods: TGocciaClassMethodMap;
    FGenericParams: string;
    FImplementsClause: string;
    { The type parameters, the superclass's type arguments and the
      `implements` list, when the parse records them. }
    FTypeRanges: TGocciaTypeRangeArray;
    FInstancePropertyTypes: TStringStringMap;
    FDecorators: TGocciaDecoratorList;
    FElements: TGocciaClassElementArray;
    FFieldOrder: TGocciaFieldOrderEntryArray;
    FErasedMembers: TGocciaErasedClassMemberArray;
    FNameOffset: Integer;
    FSourceRange: TGocciaLazySourceText;

    constructor Create(const AName, ASuperClass: string;
      const AMethods: TGocciaClassMethodMap;
      const AStaticMethods: TGocciaClassMethodMap;
      const AGetters: TGocciaGetterExpressionMap;
      const ASetters: TGocciaSetterExpressionMap;
      const AStaticProperties: TGocciaExpressionMap;
      const AInstanceProperties: TGocciaExpressionMap;
      const APrivateInstanceProperties: TGocciaExpressionMap;
      const APrivateMethods: TGocciaClassMethodMap = nil;
      const APrivateStaticProperties: TGocciaExpressionMap = nil;
      const ASuperClassExpression: TGocciaExpression = nil);
    destructor Destroy; override;
    property Name: string read FName;
    property NameOffset: Integer read FNameOffset write FNameOffset;
    property SuperClass: string read FSuperClass;
    property SourceText: string read GetSourceText write SetSourceText;
    property SourceRange: TGocciaLazySourceText read FSourceRange write FSourceRange;
    property SuperClassExpression: TGocciaExpression read FSuperClassExpression;
    property Methods: TGocciaClassMethodMap read FMethods;
    property StaticMethods: TGocciaClassMethodMap read FStaticMethods;
    property Getters: TGocciaGetterExpressionMap read FGetters;
    property Setters: TGocciaSetterExpressionMap read FSetters;
    property StaticGetters: TGocciaGetterExpressionMap read FStaticGetters;
    property StaticSetters: TGocciaSetterExpressionMap read FStaticSetters;
    property StaticProperties: TGocciaExpressionMap read FStaticProperties;
    property InstanceProperties: TGocciaExpressionMap read FInstanceProperties;
    property PrivateInstanceProperties: TGocciaExpressionMap read FPrivateInstanceProperties;
    property PrivateStaticProperties: TGocciaExpressionMap read FPrivateStaticProperties;
    property PrivateMethods: TGocciaClassMethodMap read FPrivateMethods;
    property GenericParams: string read FGenericParams write FGenericParams;
    property ImplementsClause: string read FImplementsClause write FImplementsClause;
    property TypeRanges: TGocciaTypeRangeArray read FTypeRanges write FTypeRanges;
    property InstancePropertyTypes: TStringStringMap read FInstancePropertyTypes;
    property Decorators: TGocciaDecoratorList read FDecorators write FDecorators;
  end;

  TGocciaClassDeclaration = class(TGocciaStatement)
  private
    FClassDefinition: TGocciaClassDefinition;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AClassDefinition: TGocciaClassDefinition; const ASpan: TGocciaSourceSpan);
    property ClassDefinition: TGocciaClassDefinition read FClassDefinition;
  end;

  TGocciaClassExpression = class(TGocciaExpression)
  private
    FClassDefinition: TGocciaClassDefinition;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AClassDefinition: TGocciaClassDefinition; const ASpan: TGocciaSourceSpan);
    property ClassDefinition: TGocciaClassDefinition read FClassDefinition;
  end;

  // Enums
  TGocciaEnumMember = record
    Name: string;
    // A later initializer can name the member: the name is written as an
    // identifier name, or is a string that spells one (not "%this", "a b").
    IsBinding: Boolean;
    // nil for an auto-initialized member (enum E { A, B }): 0 when it is the
    // first, the previous member's value plus one otherwise.
    Initializer: TGocciaExpression;
    // where the name starts in the source: an auto-initialized member's
    // run-time TypeError is reported there
    NameOffset: Integer;
    // where the initializer starts in the source, 0 when there is none: its
    // run-time TypeError is reported there (#2932)
    InitializerOffset: Integer;
  end;

  TGocciaEnumDeclaration = class(TGocciaStatement)
  private
    FName: string;
    FNameOffset: Integer;
    FMembers: TArray<TGocciaEnumMember>;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AName: string; const AMembers: TArray<TGocciaEnumMember>;
      const ASpan: TGocciaSourceSpan);
    property Name: string read FName;
    property NameOffset: Integer read FNameOffset write FNameOffset;
    property Members: TArray<TGocciaEnumMember> read FMembers;
  end;

  TGocciaExportEnumDeclaration = class(TGocciaStatement)
  private
    FDeclaration: TGocciaEnumDeclaration;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ADeclaration: TGocciaEnumDeclaration;
      const ASpan: TGocciaSourceSpan);
    property Declaration: TGocciaEnumDeclaration read FDeclaration;
  end;

  // TypeScript namespaces (#1551)
  // `namespace N { ... }`. It runs as TypeScript's output does: N binds an
  // object (a function, class or enum of the name declared before it in the
  // same statement list, or a namespace of the name before it there, is that
  // object; otherwise a new one), and the body runs as a function of its own,
  // called once with no this, so its var and function declarations stay in
  // it. Body is that function, made by the parser: no parameters, its block
  // the body's statements, with an exported variable a
  // TGocciaNamespaceExportVariables, an exported function, class or enum the
  // declaration followed by a TGocciaNamespaceExportBinding, and an exported
  // namespace the namespace itself (IsExported). Statements is the body as
  // written, an exported declaration as the export statement around it, for
  // goccia:ast. A dotted name (namespace A.B.C) is a namespace of each part,
  // each later part an exported namespace in the body of the one before; the
  // first part's DisplayName is the whole name and its Statements the last
  // part's. A namespace whose body holds only types (interfaces, type aliases
  // and namespaces that hold only types) is not instantiated: it binds and
  // runs nothing.
  TGocciaNamespaceDeclaration = class(TGocciaStatement)
  private
    FName: string;
    FNameOffset: Integer;
    FIsExported: Boolean;
    FDisplayName: string;
    FIsInstantiated: Boolean;
    FDeclaresBinding: Boolean;
    FExportNames, FConstExportNames: TArray<string>;
    FBody: TGocciaFunctionExpression;
    FStatements: TObjectList<TGocciaASTNode>;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    { The body as written, for goccia:ast. }
    procedure ForEachWrittenChild(const AVisitor: TGocciaASTChildVisitor);
    constructor Create(const AName: string; const ABody: TGocciaFunctionExpression;
      const AStatements: TObjectList<TGocciaASTNode>; const ASpan: TGocciaSourceSpan);
    destructor Destroy; override;
    property Name: string read FName;
    property NameOffset: Integer read FNameOffset write FNameOffset;
    { The namespace's object is the property of its name on the enclosing
      namespace's object (`export namespace` in a namespace body, or a later
      part of a dotted name), and its name a binding in that body. }
    property IsExported: Boolean read FIsExported write FIsExported;
    { the name as written: A.B.C on a dotted name's first part }
    property DisplayName: string read FDisplayName write FDisplayName;
    property IsInstantiated: Boolean read FIsInstantiated write FIsInstantiated;
    { Set by the compiler's hoisting: this namespace declares its name's
      binding (the first of its name in its statement list, after no
      function, class or enum of the name), rather than merging with one. }
    property DeclaresBinding: Boolean read FDeclaresBinding write FDeclaresBinding;
    { Set by the compiler with DeclaresBinding: the names the namespace
      exports, over every namespace of its name in its statement list, and of
      those the ones a const declares. }
    property ExportNames: TArray<string> read FExportNames write FExportNames;
    property ConstExportNames: TArray<string> read FConstExportNames write FConstExportNames;
    property Body: TGocciaFunctionExpression read FBody;
    property Statements: TObjectList<TGocciaASTNode> read FStatements;
  end;

  // `export namespace N` at a module's top level.
  TGocciaExportNamespaceDeclaration = class(TGocciaStatement)
  private
    FDeclaration: TGocciaNamespaceDeclaration;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ADeclaration: TGocciaNamespaceDeclaration;
      const ASpan: TGocciaSourceSpan);
    property Declaration: TGocciaNamespaceDeclaration read FDeclaration;
  end;

  { `export const x = 1;` (or let, var, a destructuring) in a namespace body:
    each name it binds is a property of the namespace's object, which the
    initializer sets where the statement stands; a declarator without an
    initializer sets nothing. It declares no local binding, so no hoisting
    sees the declaration it holds. }
  TGocciaNamespaceExportVariables = class(TGocciaStatement)
  private
    FDeclaration: TGocciaStatement;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ADeclaration: TGocciaStatement;
      const ASpan: TGocciaSourceSpan);
    { a TGocciaVariableDeclaration or a TGocciaDestructuringDeclaration }
    property Declaration: TGocciaStatement read FDeclaration;
  end;

  { After an exported function, class or enum in a namespace body: sets the
    namespace object's property of its name to the local binding. The parser
    makes it; it has no source text of its own. Ambient: a name an exported
    `declare let`, `declare const` or `declare var` gives, which the namespace
    exports with no value of its own (IsConst for `declare const`), so the
    body reads and writes the property and nothing runs. }
  TGocciaNamespaceExportBinding = class(TGocciaStatement)
  private
    FName: string;
    FAmbient: Boolean;
    FIsConst: Boolean;
  public
    constructor Create(const AName: string; const ASpan: TGocciaSourceSpan);
    property Name: string read FName;
    property Ambient: Boolean read FAmbient write FAmbient;
    property IsConst: Boolean read FIsConst write FIsConst;
  end;

  // Modules
  { A module specifier's part range together with the binding or export name
    and source offset the compiler needs for early errors. Name is the local
    binding name for imports and the exported name for exports and re-exports;
    LocalName is set on local exports for undefined-export errors. }
  TGocciaModuleSpecifier = record
    Range: TGocciaASTPartRange;
    Name: string;
    LocalName: string;
    NameOffset: Integer;
  end;
  TGocciaModuleSpecifierArray = array of TGocciaModuleSpecifier;

  TGocciaImportDeclaration = class(TGocciaStatement)
  private
    FModuleSpecifierStart: Integer;
    FModuleSpecifierEnd: Integer;
    FImports: TStringStringMap; // local name -> imported name
    FAttributeType: string;
    FDuplicateBinding: string;
    FModulePath: string;
    FNamespaceName: string;
    FPhase: TGocciaImportCallPhase;
    FSpecifiers: TGocciaModuleSpecifierArray;
    FAttributeRanges: TGocciaImportAttributeRangeArray;
  public
    { Where the module path's string literal is, in the parsed text. }
    procedure SetModuleSpecifierRange(const AStartOffset, AEndOffset: Integer);
    { Where each binding is, in source order: the default binding, the
      namespace, and each named import. }
    procedure SetSpecifiers(const ASpecifiers: TGocciaModuleSpecifierArray);
    { Where each import attribute is, in source order. }
    procedure SetAttributeRanges(
      const AAttributes: TGocciaImportAttributeRangeArray);
    function SpecifierOffset(const AName: string;
      const AOccurrence: Integer = 1): Integer;
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AImports: TStringStringMap;
      const AModulePath: string; const ASpan: TGocciaSourceSpan;
      const ANamespaceName: string = '';
      const APhase: TGocciaImportCallPhase = icpEvaluation;
      const AAttributeType: string = '');
    destructor Destroy; override;
    property Imports: TStringStringMap read FImports;
    property AttributeType: string read FAttributeType;
    // The first local name this declaration binds twice (two named imports
    // with one local name, or a default binding and a named one), which
    // Imports holds once. The source pipeline raises it as a Module early
    // error (ES2026 §16.2.1.1).
    property DuplicateBinding: string read FDuplicateBinding
      write FDuplicateBinding;
    property ModulePath: string read FModulePath;
    property NamespaceName: string read FNamespaceName;
    property Phase: TGocciaImportCallPhase read FPhase;
  end;

  TGocciaExportDeclaration = class(TGocciaStatement)
  private
    FExportsTable: TStringStringMap; // exported name -> local name
    FSpecifiers: TGocciaModuleSpecifierArray;
  public
    { Where each specifier is, in source order. }
    procedure SetSpecifiers(const ASpecifiers: TGocciaModuleSpecifierArray);
    function SpecifierOffset(const AName: string;
      const AByLocalName: Boolean = False): Integer;
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AExportsTable: TStringStringMap;
      const ASpan: TGocciaSourceSpan);
    destructor Destroy; override;
    property ExportsTable: TStringStringMap read FExportsTable;
  end;

  TGocciaExportDefaultDeclaration = class(TGocciaStatement)
  private
    FExpression: TGocciaExpression;
    FIsDirectDeclaration: Boolean;
    FLocalName: string;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AExpression: TGocciaExpression;
      const ALocalName: string; const AIsDirectDeclaration: Boolean;
      const ASpan: TGocciaSourceSpan);
    property Expression: TGocciaExpression read FExpression;
    property IsDirectDeclaration: Boolean read FIsDirectDeclaration;
    property LocalName: string read FLocalName;
  end;

  TGocciaExportVariableDeclaration = class(TGocciaStatement)
  private
    FDeclaration: TGocciaVariableDeclaration;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ADeclaration: TGocciaVariableDeclaration;
      const ASpan: TGocciaSourceSpan);
    property Declaration: TGocciaVariableDeclaration read FDeclaration;
  end;

  TGocciaExportDestructuringDeclaration = class(TGocciaStatement)
  private
    FDeclaration: TGocciaDestructuringDeclaration;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ADeclaration: TGocciaDestructuringDeclaration;
      const ASpan: TGocciaSourceSpan);
    property Declaration: TGocciaDestructuringDeclaration read FDeclaration;
  end;

  TGocciaExportFunctionDeclaration = class(TGocciaStatement)
  private
    FDeclaration: TGocciaFunctionDeclaration;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ADeclaration: TGocciaFunctionDeclaration;
      const ASpan: TGocciaSourceSpan);
    property Declaration: TGocciaFunctionDeclaration read FDeclaration;
  end;

  TGocciaExportClassDeclaration = class(TGocciaStatement)
  private
    FDeclaration: TGocciaClassDeclaration;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ADeclaration: TGocciaClassDeclaration;
      const ASpan: TGocciaSourceSpan);
    property Declaration: TGocciaClassDeclaration read FDeclaration;
  end;

  TGocciaReExportDeclaration = class(TGocciaStatement)
  private
    FModuleSpecifierStart: Integer;
    FModuleSpecifierEnd: Integer;
    FAttributeType: string;
    FExportsTable: TStringStringMap; // exported name -> source name
    FIsStarExport: Boolean;
    FHasNamespaceName: Boolean;
    FNamespaceNameOffset: Integer;
    FModulePath: string;
    FNamespaceName: string;
    FSpecifiers: TGocciaModuleSpecifierArray;
    FAttributeRanges: TGocciaImportAttributeRangeArray;
  public
    { Where the module path's string literal is, in the parsed text. }
    procedure SetModuleSpecifierRange(const AStartOffset, AEndOffset: Integer);
    { Where each specifier is, in source order. }
    procedure SetSpecifiers(const ASpecifiers: TGocciaModuleSpecifierArray);
    { Where each import attribute is, in source order. }
    procedure SetAttributeRanges(
      const AAttributes: TGocciaImportAttributeRangeArray);
    function SpecifierOffset(const AName: string): Integer;
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AExportsTable: TStringStringMap;
      const AModulePath: string; const ASpan: TGocciaSourceSpan;
      const AIsStarExport: Boolean = False;
      const ANamespaceName: string = '';
      const AAttributeType: string = '');
    destructor Destroy; override;
    property AttributeType: string read FAttributeType;
    property ExportsTable: TStringStringMap read FExportsTable;
    property IsStarExport: Boolean read FIsStarExport;
    property ModulePath: string read FModulePath;
    property NamespaceName: string read FNamespaceName;
    { export * as <name> from, as against export * from: the name can be the
      empty string, so its text cannot tell the two apart (#3660) }
    property HasNamespaceName: Boolean read FHasNamespaceName
      write FHasNamespaceName;
    property NamespaceNameOffset: Integer read FNamespaceNameOffset
      write FNamespaceNameOffset;
  end;

  { The type-level declaration an empty statement was erased from. Types are
    comments at run time, so the evaluator and the compiler treat every one of
    these as the empty statement it is; the kind exists for tools that report
    on the source text, which must not mistake a type declaration for a stray
    `;`. }
  TGocciaErasedTypeKind = (
    etkNone,             // `;`, or a statement erased for a reason other than types
    etkTypeAlias,        // type T = ...;
    etkInterface,        // interface I {}
    etkExportTypeAlias,  // export type T = ...;
    etkExportInterface,  // export interface I {}  export default interface I {}
    etkImport,           // import type ... from "...";
    etkExport,           // export type { A };
    etkReExport,         // export type { A } from "...";  export type * from "...";
    etkAmbient,          // declare const x: T;  declare module "m" {}  declare global {}
    etkExportAmbient,    // export declare function f(): void;
    etkOverload,         // function f(a: string): string;
    etkExportOverload    // export function f(a: string): string;
  );

  TGocciaEmptyStatement = class(TGocciaStatement)
  private
    FErasedTypeKind: TGocciaErasedTypeKind;
    FModuleParts: TGocciaASTPartRangeArray;
    FTypeRanges: TGocciaTypeRangeArray;
    FSignatureParameters: TGocciaParameterArray;
    FSignatureTypeRanges: TGocciaTypeRangeArray;
    FSignatureHeader: TGocciaFunctionExpression;
  public
    constructor Create(const ASpan: TGocciaSourceSpan;
      const AErasedTypeKind: TGocciaErasedTypeKind = etkNone);
    { The ranges of an erased `import type` or `export type` statement: each
      specifier and the module path, in source order. Offsets only: no name
      is kept, and neither the evaluator nor the compiler reads them. }
    procedure SetModuleParts(const AParts: TGocciaASTPartRangeArray);
    { What the parser read of an erased `type` or `interface` declaration
      before skipping it, when the parse records type ranges (ADR 0172): its
      type parameters, heritage and type, or its body. }
    procedure SetTypeRanges(const ARanges: TGocciaTypeRangeArray);
    { What the parser read of an overload signature: its parameters and its
      type parameters, `this` parameter and return type, as a function
      declaration reports them without its body. Neither the evaluator nor
      the compiler reads them. }
    procedure SetSignature(const AParameters: TGocciaParameterArray;
      const ATypeRanges: TGocciaTypeRangeArray);
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    property ErasedTypeKind: TGocciaErasedTypeKind read FErasedTypeKind;
    property SignatureParameters: TGocciaParameterArray
      read FSignatureParameters;
    property SignatureTypeRanges: TGocciaTypeRangeArray
      read FSignatureTypeRanges;
    { An overload signature's parameters and an empty body, never run, for the
      early errors that the compiler finds in the parameters' expressions
      (TGocciaProgram.HoldsUnrunCode). nil when no parameter holds one. }
    property SignatureHeader: TGocciaFunctionExpression
      read FSignatureHeader write FSignatureHeader;
  end;

  { A statement of a kind that is off, read under warning recovery, which an
    empty statement stands for. Skipped never runs and is kept for the early
    errors that the compiler finds in it (TGocciaProgram.HoldsUnrunCode).
    ReadAsNonStrict is a `with` statement's, which is read as non-strict code
    in strict code. Skipped is no child of the tree: what looks for code that
    runs does not see it. }
  TGocciaSkippedStatement = class(TGocciaEmptyStatement)
  private
    FSkipped: TGocciaStatement;
    FReadAsNonStrict: Boolean;
  public
    constructor Create(const ASkipped: TGocciaStatement;
      const ASpan: TGocciaSourceSpan; const AReadAsNonStrict: Boolean = False);
    property Skipped: TGocciaStatement read FSkipped;
    property ReadAsNonStrict: Boolean read FReadAsNonStrict;
  end;

  TGocciaCaseClause = class(TGocciaASTNode)
  private
    FTest: TGocciaExpression;  // Case value expression (nil for default case)
    FConsequent: TObjectList<TGocciaStatement>;  // Statements to execute
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ATest: TGocciaExpression; const AConsequent: TObjectList<TGocciaStatement>; const ASpan: TGocciaSourceSpan);
    destructor Destroy; override;
    property Test: TGocciaExpression read FTest;
    property Consequent: TObjectList<TGocciaStatement> read FConsequent;
  end;

  TGocciaSwitchStatement = class(TGocciaStatement)
  private
    FDiscriminant: TGocciaExpression;  // Expression to switch on
    FCases: TObjectList<TGocciaCaseClause>;  // List of case clauses
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const ADiscriminant: TGocciaExpression; const ACases: TObjectList<TGocciaCaseClause>; const ASpan: TGocciaSourceSpan);
    destructor Destroy; override;
    property Discriminant: TGocciaExpression read FDiscriminant;
    property Cases: TObjectList<TGocciaCaseClause> read FCases;
  end;

  TGocciaBreakStatement = class(TGocciaStatement)
  private
    FTargetLabel: string;
  public
    constructor Create(const ASpan: TGocciaSourceSpan;
      const ATargetLabel: string = '');
    property TargetLabel: string read FTargetLabel;
  end;

  TGocciaContinueStatement = class(TGocciaStatement)
  private
    FTargetLabel: string;
  public
    constructor Create(const ASpan: TGocciaSourceSpan;
      const ATargetLabel: string = '');
    property TargetLabel: string read FTargetLabel;
  end;

  TGocciaUsingDeclaration = class(TGocciaStatement)
  private
    FVariables: TArray<TGocciaVariableInfo>;
    FIsAwait: Boolean;
  public
    procedure ForEachChild(const AVisitor: TGocciaASTChildVisitor); override;
    constructor Create(const AVariables: TArray<TGocciaVariableInfo>;
      const AIsAwait: Boolean; const ASpan: TGocciaSourceSpan);
    property Variables: TArray<TGocciaVariableInfo> read FVariables;
    property IsAwait: Boolean read FIsAwait;
  end;

function HasUseStrictDirective(const ABody: TGocciaASTNode): Boolean; overload;
function HasUseStrictDirective(const AProgram: TGocciaProgram): Boolean; overload;

implementation

uses
  SysUtils,

  Goccia.Constants,
  Goccia.Keywords.Reserved;

function DirectiveStatementIsUseStrict(const AStatement: TGocciaASTNode;
  out AContinuesDirectivePrologue: Boolean): Boolean;
var
  LiteralExpression: TGocciaLiteralExpression;
  Expression: TGocciaExpression;
  SourceText: string;
begin
  Result := False;
  AContinuesDirectivePrologue := False;

  if not (AStatement is TGocciaExpressionStatement) then
    Exit;

  Expression := TGocciaExpressionStatement(AStatement).Expression;
  if not (Expression is TGocciaLiteralExpression) or Expression.Parenthesized then
    Exit;

  LiteralExpression := TGocciaLiteralExpression(Expression);
  if LiteralExpression.Kind <> lkString then
    Exit;

  AContinuesDirectivePrologue := True;
  SourceText := LiteralExpression.SourceText;
  Result := (SourceText = #34 + USE_STRICT_DIRECTIVE + #34) or
    (SourceText = #39 + USE_STRICT_DIRECTIVE + #39);
end;

// ES2026 §11.2.2 Directive Prologues and the Use Strict Directive
function HasUseStrictDirective(const ABody: TGocciaASTNode): Boolean;
var
  Block: TGocciaBlockStatement;
  I: Integer;
  ContinuesDirectivePrologue: Boolean;
begin
  Result := False;
  if not (ABody is TGocciaBlockStatement) then
    Exit;

  Block := TGocciaBlockStatement(ABody);
  for I := 0 to Block.Nodes.Count - 1 do
  begin
    if DirectiveStatementIsUseStrict(Block.Nodes[I],
      ContinuesDirectivePrologue) then
      Exit(True);
    if not ContinuesDirectivePrologue then
      Exit;
  end;
end;

function HasUseStrictDirective(const AProgram: TGocciaProgram): Boolean;
var
  I: Integer;
  ContinuesDirectivePrologue: Boolean;
begin
  Result := False;
  if not Assigned(AProgram) then
    Exit;

  for I := 0 to AProgram.Body.Count - 1 do
  begin
    if DirectiveStatementIsUseStrict(AProgram.Body[I],
      ContinuesDirectivePrologue) then
      Exit(True);
    if not ContinuesDirectivePrologue then
      Exit;
  end;
end;

{ TGocciaExpressionStatement }

  constructor TGocciaExpressionStatement.Create(const AExpression: TGocciaExpression;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FExpression := AExpression;
  end;

  { TGocciaVariableDeclaration }

  constructor TGocciaVariableDeclaration.Create(const AVariables: TArray<TGocciaVariableInfo>;
    const AIsConst: Boolean; const ASpan: TGocciaSourceSpan;
    const AIsVar: Boolean = False);
  begin
    inherited Create(ASpan);
    FVariables := AVariables;
    FIsConst := AIsConst;
    FIsVar := AIsVar;
  end;

  { TGocciaFunctionDeclaration }

  constructor TGocciaFunctionDeclaration.Create(const AName: string;
    const AFunctionExpression: TGocciaFunctionExpression;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FName := AName;
    FFunctionExpression := AFunctionExpression;
  end;

  { TGocciaDestructuringDeclaration }

  constructor TGocciaDestructuringDeclaration.Create(const APattern: TGocciaDestructuringPattern; const AInitializer: TGocciaExpression; const AIsConst: Boolean; const ASpan: TGocciaSourceSpan; const AIsVar: Boolean = False);
  begin
    inherited Create(ASpan);
    FPattern := APattern;
    FInitializer := AInitializer;
    FIsConst := AIsConst;
    FIsVar := AIsVar;
  end;

  { TGocciaBlockStatement }

  constructor TGocciaBlockStatement.Create(const ANodes: TObjectList<TGocciaASTNode>;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FNodes := ANodes;
  end;

  function TGocciaBlockStatement.GetNodes: TObjectList<TGocciaASTNode>;
  begin
    if FNodes = nil then
      CreateNodes;
    Result := FNodes;
  end;

  // Out of line, so a read of a block that has its list stays a field read.
  // Two readers of one tree that both find no list keep the same one.
  procedure TGocciaBlockStatement.CreateNodes;
  var
    Created: TObjectList<TGocciaASTNode>;
  begin
    Created := TObjectList<TGocciaASTNode>.Create(True);
    if InterlockedCompareExchange(Pointer(FNodes), Pointer(Created), nil) <> nil then
      Created.Free;
  end;

  function TGocciaBlockStatement.NodeCount: Integer;
  begin
    if FNodes = nil then
      Result := 0
    else
      Result := FNodes.Count;
  end;

  constructor TGocciaLazyFunctionBody.Create(const ALazyId: Integer;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(nil, ASpan);
    FLazyId := ALazyId;
  end;

  { TGocciaClassDefinition }

  constructor TGocciaClassDefinition.Create(const AName, ASuperClass: string;
    const AMethods: TGocciaClassMethodMap;
    const AStaticMethods: TGocciaClassMethodMap;
    const AGetters: TGocciaGetterExpressionMap;
    const ASetters: TGocciaSetterExpressionMap;
    const AStaticProperties: TGocciaExpressionMap;
    const AInstanceProperties: TGocciaExpressionMap;
    const APrivateInstanceProperties: TGocciaExpressionMap;
    const APrivateMethods: TGocciaClassMethodMap = nil;
    const APrivateStaticProperties: TGocciaExpressionMap = nil;
    const ASuperClassExpression: TGocciaExpression = nil);
  begin
    FName := AName;
    FSuperClass := ASuperClass;
    FSuperClassExpression := ASuperClassExpression;
    FMethods := AMethods;
    FStaticMethods := AStaticMethods;
    FGetters := AGetters;
    FSetters := ASetters;
    FStaticGetters := TGocciaGetterExpressionMap.Create;
    FStaticSetters := TGocciaSetterExpressionMap.Create;
    SetLength(FComputedStaticGetters, 0);
    SetLength(FComputedStaticSetters, 0);
    SetLength(FComputedInstanceGetters, 0);
    SetLength(FComputedInstanceSetters, 0);
    FStaticProperties := AStaticProperties;
    FInstanceProperties := AInstanceProperties;
    FPrivateInstanceProperties := APrivateInstanceProperties;

    if Assigned(APrivateMethods) then
      FPrivateMethods := APrivateMethods
    else
      FPrivateMethods := TGocciaClassMethodMap.Create;

    if Assigned(APrivateStaticProperties) then
      FPrivateStaticProperties := APrivateStaticProperties
    else
      FPrivateStaticProperties := TGocciaExpressionMap.Create;

    FInstancePropertyTypes := TStringStringMap.Create;
  end;

  destructor TGocciaClassDefinition.Destroy;
  begin
    FMethods.Free;
    FStaticMethods.Free;
    FGetters.Free;
    FSetters.Free;
    FStaticGetters.Free;
    FStaticSetters.Free;
    FStaticProperties.Free;
    FInstanceProperties.Free;
    FPrivateInstanceProperties.Free;
    FInstancePropertyTypes.Free;
    FPrivateMethods.Free;
    FPrivateStaticProperties.Free;
    inherited;
  end;

  { TGocciaIfStatement }

  constructor TGocciaIfStatement.Create(const ACondition: TGocciaExpression;
    const AConsequent, AAlternate: TGocciaStatement; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FCondition := ACondition;
    FConsequent := AConsequent;
    FAlternate := AAlternate;
  end;

  { TGocciaForStatement }

  constructor TGocciaForStatement.Create(const AInit: TGocciaStatement; const ACondition: TGocciaExpression;
    const AUpdate: TGocciaExpression; const ABody: TGocciaStatement; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FInit := AInit;
    FCondition := ACondition;
    FUpdate := AUpdate;
    FBody := ABody;
  end;

  { TGocciaForOfStatement }

  constructor TGocciaForOfStatement.Create(const AIsConst: Boolean; const ABindingName: string;
    const ABindingPattern: TGocciaDestructuringPattern; const AIterable: TGocciaExpression;
    const ABody: TGocciaStatement; const ASpan: TGocciaSourceSpan;
    const AMatchPattern: TGocciaMatchPattern = nil;
    const AAssignmentTarget: TGocciaDestructuringPattern = nil;
    const AIsUsing: Boolean = False;
    const AIsAwaitUsing: Boolean = False);
begin
  inherited Create(ASpan);
  FIsConst := AIsConst;
  FBindingName := ABindingName;
  FBindingPattern := ABindingPattern;
  FAssignmentTarget := AAssignmentTarget;
  FMatchPattern := AMatchPattern;
  FIterable := AIterable;
  FBody := ABody;
  FIsUsing := AIsUsing;
  FIsAwaitUsing := AIsAwaitUsing;
end;

{ TGocciaForInStatement }

constructor TGocciaForInStatement.Create(const AIsConst: Boolean;
  const ABindingName: string;
  const ABindingPattern: TGocciaDestructuringPattern;
  const AObjectExpression: TGocciaExpression; const ABody: TGocciaStatement;
  const ASpan: TGocciaSourceSpan;
  const AAssignmentTarget: TGocciaDestructuringPattern = nil);
begin
  inherited Create(ASpan);
  FIsConst := AIsConst;
  FBindingName := ABindingName;
  FBindingPattern := ABindingPattern;
  FAssignmentTarget := AAssignmentTarget;
  FObjectExpression := AObjectExpression;
  FBody := ABody;
end;

  { TGocciaReturnStatement }

  constructor TGocciaReturnStatement.Create(const AValue: TGocciaExpression;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FHasExpression := AValue <> nil;
    if AValue = nil then
      FValue := TGocciaLiteralExpression.CreateUndefined(ASpan)
    else
      FValue := AValue;
  end;

  { TGocciaThrowStatement }

  constructor TGocciaThrowStatement.Create(const AValue: TGocciaExpression;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FValue := AValue;
  end;

  { TGocciaTryStatement }

  constructor TGocciaTryStatement.Create(const ABlock: TGocciaBlockStatement;
    const ACatchParam: string; const ACatchBlock, AFinallyBlock: TGocciaBlockStatement;
    const ASpan: TGocciaSourceSpan; const ACatchPattern: TGocciaMatchPattern = nil;
    const ACatchBindingPattern: TGocciaDestructuringPattern = nil);
begin
  inherited Create(ASpan);
  FBlock := ABlock;
  FCatchParam := ACatchParam;
  FCatchBlock := ACatchBlock;
  FFinallyBlock := AFinallyBlock;
  FCatchPattern := ACatchPattern;
  FCatchBindingPattern := ACatchBindingPattern;
end;

  { TGocciaClassMethod }

    constructor TGocciaClassMethod.Create(const AName: string; const AParameters: TGocciaParameterArray;
    const ABody: TGocciaASTNode; const AIsStatic: Boolean; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FName := AName;
    FParameters := AParameters;
    FBody := ABody;
    FIsStatic := AIsStatic;
  end;

  { TGocciaClassDeclaration }

  constructor TGocciaClassDeclaration.Create(const AClassDefinition: TGocciaClassDefinition; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FClassDefinition := AClassDefinition;
  end;

  { TGocciaClassExpression }

  constructor TGocciaClassExpression.Create(const AClassDefinition: TGocciaClassDefinition; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FClassDefinition := AClassDefinition;
  end;

  { TGocciaEnumDeclaration }

  constructor TGocciaEnumDeclaration.Create(const AName: string;
    const AMembers: TArray<TGocciaEnumMember>; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FName := AName;
    FMembers := AMembers;
  end;

  { TGocciaNamespaceDeclaration }

  constructor TGocciaNamespaceDeclaration.Create(const AName: string;
    const ABody: TGocciaFunctionExpression;
    const AStatements: TObjectList<TGocciaASTNode>; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FName := AName;
    FBody := ABody;
    FStatements := AStatements;
    FDisplayName := AName;
    FIsInstantiated := True;
  end;

  destructor TGocciaNamespaceDeclaration.Destroy;
  begin
    // The arena owns the nodes the list holds.
    if Assigned(FStatements) then
      FStatements.OwnsObjects := False;
    FStatements.Free;
    inherited;
  end;

  { TGocciaExportNamespaceDeclaration }

  constructor TGocciaExportNamespaceDeclaration.Create(
    const ADeclaration: TGocciaNamespaceDeclaration; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FDeclaration := ADeclaration;
  end;

  { TGocciaNamespaceExportVariables }

  constructor TGocciaNamespaceExportVariables.Create(
    const ADeclaration: TGocciaStatement; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FDeclaration := ADeclaration;
  end;

  { TGocciaNamespaceExportBinding }

  constructor TGocciaNamespaceExportBinding.Create(const AName: string;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FName := AName;
  end;

  { TGocciaExportEnumDeclaration }

  constructor TGocciaExportEnumDeclaration.Create(const ADeclaration: TGocciaEnumDeclaration;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FDeclaration := ADeclaration;
  end;

  { TGocciaImportDeclaration }

  constructor TGocciaImportDeclaration.Create(const AImports: TStringStringMap;
    const AModulePath: string; const ASpan: TGocciaSourceSpan;
    const ANamespaceName: string; const APhase: TGocciaImportCallPhase;
    const AAttributeType: string);
  begin
    inherited Create(ASpan);
    FImports := AImports;
    FAttributeType := AAttributeType;
    FModulePath := AModulePath;
    FNamespaceName := ANamespaceName;
    FPhase := APhase;
  end;

  { TGocciaExportDeclaration }

  constructor TGocciaExportDeclaration.Create(const AExportsTable: TStringStringMap;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FExportsTable := AExportsTable;
  end;

  { TGocciaExportDefaultDeclaration }

  constructor TGocciaExportDefaultDeclaration.Create(
    const AExpression: TGocciaExpression; const ALocalName: string;
    const AIsDirectDeclaration: Boolean; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FExpression := AExpression;
    FIsDirectDeclaration := AIsDirectDeclaration;
    FLocalName := ALocalName;
  end;

  { TGocciaExportVariableDeclaration }

  constructor TGocciaExportVariableDeclaration.Create(const ADeclaration: TGocciaVariableDeclaration;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FDeclaration := ADeclaration;
  end;

  { TGocciaExportDestructuringDeclaration }

  constructor TGocciaExportDestructuringDeclaration.Create(
    const ADeclaration: TGocciaDestructuringDeclaration;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FDeclaration := ADeclaration;
  end;

  { TGocciaExportFunctionDeclaration }

  constructor TGocciaExportFunctionDeclaration.Create(
    const ADeclaration: TGocciaFunctionDeclaration;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FDeclaration := ADeclaration;
  end;

  { TGocciaExportClassDeclaration }

  constructor TGocciaExportClassDeclaration.Create(
    const ADeclaration: TGocciaClassDeclaration;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FDeclaration := ADeclaration;
  end;

  { TGocciaReExportDeclaration }

  constructor TGocciaReExportDeclaration.Create(const AExportsTable: TStringStringMap;
    const AModulePath: string; const ASpan: TGocciaSourceSpan;
    const AIsStarExport: Boolean = False; const ANamespaceName: string = '';
    const AAttributeType: string = '');
  begin
    inherited Create(ASpan);
    FAttributeType := AAttributeType;
    FExportsTable := AExportsTable;
    FIsStarExport := AIsStarExport;
    FModulePath := AModulePath;
    FNamespaceName := ANamespaceName;
  end;

  { TGocciaEmptyStatement }

  constructor TGocciaEmptyStatement.Create(const ASpan: TGocciaSourceSpan;
    const AErasedTypeKind: TGocciaErasedTypeKind = etkNone);
  begin
    inherited Create(ASpan);
    FErasedTypeKind := AErasedTypeKind;
  end;

  { TGocciaSkippedStatement }

  constructor TGocciaSkippedStatement.Create(const ASkipped: TGocciaStatement;
    const ASpan: TGocciaSourceSpan; const AReadAsNonStrict: Boolean = False);
  begin
    inherited Create(ASpan);
    FSkipped := ASkipped;
    FReadAsNonStrict := AReadAsNonStrict;
  end;

  { TGocciaWhileStatement }

  constructor TGocciaWhileStatement.Create(const ACondition: TGocciaExpression; const ABody: TGocciaStatement; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FCondition := ACondition;
    FBody := ABody;
  end;

  { TGocciaDoWhileStatement }

  constructor TGocciaDoWhileStatement.Create(const ABody: TGocciaStatement; const ACondition: TGocciaExpression; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FBody := ABody;
    FCondition := ACondition;
  end;

  { TGocciaWithStatement }

  constructor TGocciaWithStatement.Create(
    const AObjectExpression: TGocciaExpression; const ABody: TGocciaStatement;
    const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FObjectExpression := AObjectExpression;
    FBody := ABody;
  end;

  { TGocciaCaseClause }

  constructor TGocciaCaseClause.Create(const ATest: TGocciaExpression; const AConsequent: TObjectList<TGocciaStatement>; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FTest := ATest;
    FConsequent := AConsequent;
  end;

  destructor TGocciaCaseClause.Destroy;
  begin
    if Assigned(FConsequent) then
      FConsequent.OwnsObjects := False;
    FConsequent.Free;
    inherited;
  end;

  { TGocciaSwitchStatement }

  constructor TGocciaSwitchStatement.Create(const ADiscriminant: TGocciaExpression; const ACases: TObjectList<TGocciaCaseClause>; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FDiscriminant := ADiscriminant;
    FCases := ACases;
  end;

  destructor TGocciaSwitchStatement.Destroy;
  begin
    if Assigned(FCases) then
      FCases.OwnsObjects := False;
    FCases.Free;
    inherited;
  end;

  { TGocciaBreakStatement }

  constructor TGocciaBreakStatement.Create(const ASpan: TGocciaSourceSpan;
    const ATargetLabel: string);
  begin
    inherited Create(ASpan);
    FTargetLabel := ATargetLabel;
  end;

  { TGocciaContinueStatement }

  constructor TGocciaContinueStatement.Create(const ASpan: TGocciaSourceSpan;
    const ATargetLabel: string);
  begin
    inherited Create(ASpan);
    FTargetLabel := ATargetLabel;
  end;

  { Execute / Evaluate overrides }

  { TGocciaUsingDeclaration }

  constructor TGocciaUsingDeclaration.Create(const AVariables: TArray<TGocciaVariableInfo>;
    const AIsAwait: Boolean; const ASpan: TGocciaSourceSpan);
  begin
    inherited Create(ASpan);
    FVariables := AVariables;
    FIsAwait := AIsAwait;
  end;

  destructor TGocciaBlockStatement.Destroy;
  begin
    if Assigned(FNodes) then
      FNodes.OwnsObjects := False;
    FNodes.Free;
    inherited;
  end;

  destructor TGocciaImportDeclaration.Destroy;
  begin
    FImports.Free;
    inherited;
  end;

  destructor TGocciaExportDeclaration.Destroy;
  begin
    FExportsTable.Free;
    inherited;
  end;

  destructor TGocciaReExportDeclaration.Destroy;
  begin
    FExportsTable.Free;
    inherited;
  end;


{ ForEachChild }

procedure VisitVariables(const AVisitor: TGocciaASTChildVisitor;
  const AVariables: TArray<TGocciaVariableInfo>);
var
  I: Integer;
begin
  for I := 0 to High(AVariables) do
  begin
    AVisitor.VisitChild(AVariables[I].Pattern);
    VisitTypeRanges(AVisitor, AVariables[I].TypeRanges);
    AVisitor.VisitChild(AVariables[I].Initializer);
  end;
end;

procedure VisitDecorators(const AVisitor: TGocciaASTChildVisitor;
  const ADecorators: TGocciaDecoratorList);
var
  I: Integer;
begin
  for I := 0 to High(ADecorators) do
    AVisitor.VisitChild(ADecorators[I]);
end;

function MemberPartKind(const AKind: TGocciaClassElementKind): TGocciaASTPartKind;
begin
  case AKind of
    cekField: Result := apkClassField;
    cekAccessor: Result := apkClassAccessor;
    cekStaticBlock: Result := apkStaticBlock;
  else
    Result := apkClassMethod;
  end;
end;

{ A class's children are its decorators, its heritage, and its members in
  source order, each member a part around its decorators, its computed key
  and its value. The element array holds every member but a plain instance
  field, which only the field order holds; the per-kind maps hold the same
  members again, grouped by kind, for the evaluator. The two lists are each
  in source order and are merged by position. }
procedure ForEachClassChild(const AVisitor: TGocciaASTChildVisitor;
  const ADefinition: TGocciaClassDefinition);
var
  ElementIndex, FieldIndex, I: Integer;
  Flags: TGocciaASTPartFlags;

  { A decorated instance field is in both lists, the field order not
    naming the element it duplicates; the element is the one reported. }
  function IsElementField(const AInitializer: TGocciaExpression): Boolean;
  var
    J: Integer;
  begin
    Result := False;
    if not Assigned(AInitializer) then
      Exit;
    for J := 0 to High(ADefinition.FElements) do
      if ADefinition.FElements[J].FieldInitializer = AInitializer then
        Exit(True);
  end;

  procedure NextField;
  begin
    while (FieldIndex <= High(ADefinition.FFieldOrder)) and
          ((ADefinition.FFieldOrder[FieldIndex].ElementIndex >= 0) or
           IsElementField(ADefinition.FFieldOrder[FieldIndex].FieldInitializer)) do
      Inc(FieldIndex);
  end;

  function FieldComesFirst: Boolean;
  begin
    if FieldIndex > High(ADefinition.FFieldOrder) then
      Exit(False);
    if ElementIndex > High(ADefinition.FElements) then
      Exit(True);
    Result := ADefinition.FFieldOrder[FieldIndex].StartOffset <
      ADefinition.FElements[ElementIndex].StartOffset;
  end;

begin
  if not Assigned(ADefinition) then
    Exit;
  VisitDecorators(AVisitor, ADefinition.Decorators);
  VisitTypeRanges(AVisitor, ADefinition.TypeRanges, trfTypeParameters);
  AVisitor.VisitChild(ADefinition.SuperClassExpression);
  VisitTypeRanges(AVisitor, ADefinition.TypeRanges, trfAfterTypeParameters);

  ElementIndex := 0;
  FieldIndex := 0;
  NextField;
  while (ElementIndex <= High(ADefinition.FElements)) or
        (FieldIndex <= High(ADefinition.FFieldOrder)) do
  begin
    if FieldComesFirst then
    begin
      with ADefinition.FFieldOrder[FieldIndex] do
      begin
        Flags := [];
        if IsComputed then
          Include(Flags, apfComputed);
        AVisitor.EnterPart(apkClassField, StartOffset, EndOffset, Flags);
        VisitPartRange(AVisitor, Key);
        AVisitor.VisitChild(ComputedKeyExpression);
        VisitTypeRanges(AVisitor, TypeRanges);
        AVisitor.VisitChild(FieldInitializer);
        AVisitor.LeavePart;
      end;
      Inc(FieldIndex);
      NextField;
    end
    else
    begin
      with ADefinition.FElements[ElementIndex] do
      begin
        Flags := [];
        if IsStatic then
          Include(Flags, apfStatic);
        if IsComputed then
          Include(Flags, apfComputed);
        AVisitor.EnterPart(MemberPartKind(Kind), StartOffset, EndOffset, Flags);
        for I := 0 to High(Decorators) do
          AVisitor.VisitChild(Decorators[I]);
        VisitPartRange(AVisitor, Key);
        AVisitor.VisitChild(ComputedKeyExpression);
        AVisitor.VisitChild(MethodNode);
        { An auto-accessor's getter and setter are written by the parser,
          not the source; its initializer is the field's. }
        if Kind <> cekAccessor then
        begin
          AVisitor.VisitChild(GetterNode);
          AVisitor.VisitChild(SetterNode);
        end;
        if Kind in [cekField, cekAccessor] then
          VisitTypeRanges(AVisitor, TypeRanges);
        AVisitor.VisitChild(FieldInitializer);
        AVisitor.VisitChild(StaticBlockBody);
        AVisitor.LeavePart;
      end;
      Inc(ElementIndex);
    end;
  end;
end;

procedure TGocciaExpressionStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FExpression);
end;

procedure TGocciaVariableDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  VisitVariables(AVisitor, FVariables);
end;

procedure TGocciaUsingDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  VisitVariables(AVisitor, FVariables);
end;

procedure TGocciaFunctionDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FFunctionExpression);
end;

procedure TGocciaDestructuringDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FPattern);
  AVisitor.VisitChild(FInitializer);
end;

procedure TGocciaBlockStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
var
  I: Integer;
begin
  for I := 0 to NodeCount - 1 do
    AVisitor.VisitChild(FNodes[I]);
end;

procedure TGocciaIfStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FCondition);
  AVisitor.VisitChild(FConsequent);
  AVisitor.VisitChild(FAlternate);
end;

procedure TGocciaForStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FInit);
  AVisitor.VisitChild(FCondition);
  AVisitor.VisitChild(FUpdate);
  AVisitor.VisitChild(FBody);
end;

procedure TGocciaWhileStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FCondition);
  AVisitor.VisitChild(FBody);
end;

procedure TGocciaDoWhileStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FBody);
  AVisitor.VisitChild(FCondition);
end;

procedure TGocciaWithStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FObjectExpression);
  AVisitor.VisitChild(FBody);
end;

procedure TGocciaForOfStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FBindingPattern);
  AVisitor.VisitChild(FAssignmentTarget);
  AVisitor.VisitChild(FMatchPattern);
  AVisitor.VisitChild(FIterable);
  AVisitor.VisitChild(FBody);
end;

procedure TGocciaForInStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FBindingPattern);
  AVisitor.VisitChild(FAssignmentTarget);
  AVisitor.VisitChild(FObjectExpression);
  AVisitor.VisitChild(FBody);
end;

procedure TGocciaReturnStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FValue);
end;

procedure TGocciaThrowStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FValue);
end;

procedure TGocciaTryStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FBlock);
  AVisitor.VisitChild(FCatchBindingPattern);
  VisitTypeRanges(AVisitor, FCatchParamTypeRanges);
  AVisitor.VisitChild(FCatchPattern);
  AVisitor.VisitChild(FCatchBlock);
  AVisitor.VisitChild(FFinallyBlock);
end;

procedure TGocciaClassMethod.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  VisitTypeRanges(AVisitor, TypeRanges, trfTypeParameters);
  ForEachParameterChild(AVisitor, FParameters);
  VisitTypeRanges(AVisitor, TypeRanges, trfAfterTypeParameters);
  AVisitor.VisitChild(FBody);
end;

procedure TGocciaClassDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  ForEachClassChild(AVisitor, FClassDefinition);
end;

procedure TGocciaClassExpression.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  ForEachClassChild(AVisitor, FClassDefinition);
end;

procedure TGocciaEnumDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
var
  I: Integer;
begin
  for I := 0 to High(FMembers) do
    // An auto-initialized member (enum E { A, B }) has no initializer.
    if Assigned(FMembers[I].Initializer) then
      AVisitor.VisitChild(FMembers[I].Initializer);
end;

procedure TGocciaNamespaceDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FBody);
end;

procedure TGocciaNamespaceDeclaration.ForEachWrittenChild(
  const AVisitor: TGocciaASTChildVisitor);
var
  I: Integer;
begin
  for I := 0 to FStatements.Count - 1 do
    AVisitor.VisitChild(FStatements[I]);
end;

procedure TGocciaExportNamespaceDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FDeclaration);
end;

procedure TGocciaNamespaceExportVariables.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FDeclaration);
end;

procedure TGocciaExportEnumDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FDeclaration);
end;

procedure TGocciaExportDefaultDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FExpression);
end;

procedure TGocciaExportVariableDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FDeclaration);
end;

procedure TGocciaExportDestructuringDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FDeclaration);
end;

procedure TGocciaExportFunctionDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FDeclaration);
end;

procedure TGocciaExportClassDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  AVisitor.VisitChild(FDeclaration);
end;

procedure TGocciaCaseClause.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
var
  I: Integer;
begin
  AVisitor.VisitChild(FTest);
  for I := 0 to FConsequent.Count - 1 do
    AVisitor.VisitChild(FConsequent[I]);
end;

procedure TGocciaSwitchStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
var
  I: Integer;
begin
  AVisitor.VisitChild(FDiscriminant);
  for I := 0 to FCases.Count - 1 do
    AVisitor.VisitChild(FCases[I]);
end;


procedure VisitModuleSpecifiers(const AVisitor: TGocciaASTChildVisitor;
  const ASpecifiers: TGocciaModuleSpecifierArray);
var
  I: Integer;
begin
  for I := 0 to High(ASpecifiers) do
    VisitPartRange(AVisitor, ASpecifiers[I].Range);
end;

function FindModuleSpecifierOffset(
  const ASpecifiers: TGocciaModuleSpecifierArray; const AName: string;
  const AByLocalName: Boolean = False;
  const AOccurrence: Integer = 1): Integer;
var
  I, Matched: Integer;
  Candidate: string;
begin
  Result := -1;
  Matched := 0;
  for I := 0 to High(ASpecifiers) do
  begin
    if apfTypeOnly in ASpecifiers[I].Range.Flags then
      Continue;
    if AByLocalName then
      Candidate := ASpecifiers[I].LocalName
    else
      Candidate := ASpecifiers[I].Name;
    if Candidate = AName then
    begin
      Inc(Matched);
      if Matched = AOccurrence then
        Exit(ASpecifiers[I].NameOffset);
    end;
  end;
end;

procedure TGocciaImportDeclaration.SetModuleSpecifierRange(const AStartOffset,
  AEndOffset: Integer);
begin
  FModuleSpecifierStart := AStartOffset;
  FModuleSpecifierEnd := AEndOffset;
end;

procedure TGocciaImportDeclaration.SetSpecifiers(
  const ASpecifiers: TGocciaModuleSpecifierArray);
begin
  FSpecifiers := ASpecifiers;
end;

procedure TGocciaImportDeclaration.SetAttributeRanges(
  const AAttributes: TGocciaImportAttributeRangeArray);
begin
  FAttributeRanges := AAttributes;
end;

function TGocciaImportDeclaration.SpecifierOffset(const AName: string;
  const AOccurrence: Integer): Integer;
begin
  Result := FindModuleSpecifierOffset(FSpecifiers, AName, False, AOccurrence);
end;

procedure TGocciaImportDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  VisitModuleSpecifiers(AVisitor, FSpecifiers);
  if FModuleSpecifierEnd > FModuleSpecifierStart then
  begin
    AVisitor.EnterPart(apkModuleSpecifier, FModuleSpecifierStart,
      FModuleSpecifierEnd, []);
    AVisitor.LeavePart;
  end;
  VisitImportAttributes(AVisitor, FAttributeRanges);
end;

procedure TGocciaReExportDeclaration.SetModuleSpecifierRange(
  const AStartOffset, AEndOffset: Integer);
begin
  FModuleSpecifierStart := AStartOffset;
  FModuleSpecifierEnd := AEndOffset;
end;

procedure TGocciaReExportDeclaration.SetSpecifiers(
  const ASpecifiers: TGocciaModuleSpecifierArray);
begin
  FSpecifiers := ASpecifiers;
end;

procedure TGocciaReExportDeclaration.SetAttributeRanges(
  const AAttributes: TGocciaImportAttributeRangeArray);
begin
  FAttributeRanges := AAttributes;
end;

function TGocciaReExportDeclaration.SpecifierOffset(
  const AName: string): Integer;
begin
  if FIsStarExport then
    Result := FNamespaceNameOffset
  else
    Result := FindModuleSpecifierOffset(FSpecifiers, AName);
end;

procedure TGocciaReExportDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  VisitModuleSpecifiers(AVisitor, FSpecifiers);
  if FModuleSpecifierEnd > FModuleSpecifierStart then
  begin
    AVisitor.EnterPart(apkModuleSpecifier, FModuleSpecifierStart,
      FModuleSpecifierEnd, []);
    AVisitor.LeavePart;
  end;
  VisitImportAttributes(AVisitor, FAttributeRanges);
end;

procedure TGocciaExportDeclaration.SetSpecifiers(
  const ASpecifiers: TGocciaModuleSpecifierArray);
begin
  FSpecifiers := ASpecifiers;
end;

function TGocciaExportDeclaration.SpecifierOffset(const AName: string;
  const AByLocalName: Boolean): Integer;
begin
  Result := FindModuleSpecifierOffset(FSpecifiers, AName, AByLocalName);
end;

procedure TGocciaExportDeclaration.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  VisitModuleSpecifiers(AVisitor, FSpecifiers);
end;

procedure TGocciaEmptyStatement.SetModuleParts(
  const AParts: TGocciaASTPartRangeArray);
begin
  FModuleParts := AParts;
end;

procedure TGocciaEmptyStatement.SetTypeRanges(
  const ARanges: TGocciaTypeRangeArray);
begin
  FTypeRanges := ARanges;
end;

procedure TGocciaEmptyStatement.SetSignature(
  const AParameters: TGocciaParameterArray;
  const ATypeRanges: TGocciaTypeRangeArray);
begin
  FSignatureParameters := AParameters;
  FSignatureTypeRanges := ATypeRanges;
end;

procedure TGocciaEmptyStatement.ForEachChild(
  const AVisitor: TGocciaASTChildVisitor);
begin
  VisitPartRanges(AVisitor, FModuleParts);
  VisitTypeRanges(AVisitor, FTypeRanges);
  VisitTypeRanges(AVisitor, FSignatureTypeRanges, trfTypeParameters);
  ForEachParameterChild(AVisitor, FSignatureParameters);
  VisitTypeRanges(AVisitor, FSignatureTypeRanges, trfAfterTypeParameters);
end;


function TGocciaClassMethod.GetSourceText: string;
begin
  Result := FSourceRange.Get;
end;

procedure TGocciaClassMethod.SetSourceText(const AValue: string);
begin
  FSourceRange.SetText(AValue);
end;

function TGocciaClassDefinition.GetSourceText: string;
begin
  Result := FSourceRange.Get;
end;

procedure TGocciaClassDefinition.SetSourceText(const AValue: string);
begin
  FSourceRange.SetText(AValue);
end;

end.
