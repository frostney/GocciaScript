{ A block's statement list (#3938): an empty block `{}` is parsed without a
  list, which was most of what each one cost to parse and free, and a reader
  that asks for the list still gets one. }

program Goccia.AST.Statements.Test;

{$I Goccia.inc}

uses
  Classes,
  SysUtils,

  TestingPascalLibrary,

  Goccia.AST.Node,
  Goccia.AST.Statements,
  Goccia.Error,
  Goccia.SourcePipeline,
  Goccia.TestSetup;

type
  // Reads the list field the parse leaves unset for an empty block.
  TBlockListProbe = class(TGocciaBlockStatement)
  end;

  TTestBlockStatementList = class(TTestSuite)
  public
    procedure SetupTests; override;

    procedure TestEmptyBlockHasNoList;
    procedure TestBlockKeepsItsStatements;
    procedure TestNodesOfEmptyBlockIsOneEmptyList;
    procedure TestDuplicateDeclarationBesideEmptyBlocksIsRefused;
    procedure TestUnclosedBlockIsRefused;
  end;

function ParseSource(const ASource: string): TGocciaProgram;
var
  Lines: TStringList;
  PipelineResult: TGocciaSourcePipelineResult;
begin
  Lines := TStringList.Create;
  try
    Lines.Text := ASource;
    PipelineResult := TGocciaSourcePipeline.Parse(Lines, 'block-test.js',
      TGocciaSourcePipeline.DefaultOptions);
    try
      Result := PipelineResult.TakeProgramNode;
    finally
      PipelineResult.Free;
    end;
  finally
    Lines.Free;
  end;
end;

function HasList(const ABlock: TGocciaBlockStatement): Boolean;
begin
  // Through Pointer: the probe adds no fields, and a class cast is checked
  // in builds with object checks on, which would refuse a parsed block.
  Result := Assigned(TBlockListProbe(Pointer(ABlock)).FNodes);
end;

function ParseRaises(const ASource: string): Boolean;
begin
  Result := False;
  try
    ParseSource(ASource).Free;
  except
    on TGocciaSyntaxError do
      Result := True;
  end;
end;

procedure TTestBlockStatementList.SetupTests;
begin
  Test('An empty block is parsed without a statement list',
    TestEmptyBlockHasNoList);
  Test('A block with statements keeps them in order, an empty one among them',
    TestBlockKeepsItsStatements);
  Test('Nodes of an empty block is one empty list, made when first asked for',
    TestNodesOfEmptyBlockIsOneEmptyList);
  Test('A name declared twice beside empty blocks is still refused',
    TestDuplicateDeclarationBesideEmptyBlocksIsRefused);
  Test('A block without its closing brace is refused, empty or not',
    TestUnclosedBlockIsRefused);
end;

procedure TTestBlockStatementList.TestEmptyBlockHasNoList;
var
  ProgramNode: TGocciaProgram;
  I: Integer;
begin
  ProgramNode := ParseSource('{}{}' + #10 + '{ }');
  try
    Expect<Integer>(ProgramNode.Body.Count).ToBe(3);
    for I := 0 to ProgramNode.Body.Count - 1 do
    begin
      Expect<Boolean>(ProgramNode.Body[I] is TGocciaBlockStatement).ToBe(True);
      Expect<Integer>(TGocciaBlockStatement(ProgramNode.Body[I]).NodeCount).ToBe(0);
      Expect<Boolean>(HasList(TGocciaBlockStatement(ProgramNode.Body[I]))).ToBe(False);
    end;
  finally
    ProgramNode.Free;
  end;
end;

procedure TTestBlockStatementList.TestBlockKeepsItsStatements;
var
  ProgramNode: TGocciaProgram;
  Outer, Inner: TGocciaBlockStatement;
begin
  ProgramNode := ParseSource('{ 1; {} let a = 2; }');
  try
    Outer := TGocciaBlockStatement(ProgramNode.Body[0]);
    Expect<Integer>(Outer.NodeCount).ToBe(3);
    Expect<Boolean>(HasList(Outer)).ToBe(True);
    Expect<Boolean>(Outer.Nodes[0] is TGocciaExpressionStatement).ToBe(True);
    Expect<Boolean>(Outer.Nodes[1] is TGocciaBlockStatement).ToBe(True);
    Expect<Boolean>(Outer.Nodes[2] is TGocciaVariableDeclaration).ToBe(True);
    Inner := TGocciaBlockStatement(Outer.Nodes[1]);
    Expect<Integer>(Inner.NodeCount).ToBe(0);
    Expect<Boolean>(HasList(Inner)).ToBe(False);
  finally
    ProgramNode.Free;
  end;
end;

procedure TTestBlockStatementList.TestNodesOfEmptyBlockIsOneEmptyList;
var
  ProgramNode: TGocciaProgram;
  Block: TGocciaBlockStatement;
  First: TObject;
begin
  ProgramNode := ParseSource('{}');
  try
    Block := TGocciaBlockStatement(ProgramNode.Body[0]);
    First := Block.Nodes;
    Expect<Boolean>(Assigned(First)).ToBe(True);
    Expect<Integer>(Block.Nodes.Count).ToBe(0);
    Expect<Boolean>(TObject(Block.Nodes) = First).ToBe(True);
    Expect<Integer>(Block.NodeCount).ToBe(0);
  finally
    { The block frees the list it made; heaptrc, which the memory-safety job
      runs, would show one left behind. }
    ProgramNode.Free;
  end;
end;

procedure TTestBlockStatementList.TestDuplicateDeclarationBesideEmptyBlocksIsRefused;
begin
  Expect<Boolean>(ParseRaises('{} let a; {} let a;')).ToBe(True);
  Expect<Boolean>(ParseRaises('{ let b; {} let b; }')).ToBe(True);
  Expect<Boolean>(ParseRaises('{} let d; { {} let d; }')).ToBe(False);
end;

procedure TTestBlockStatementList.TestUnclosedBlockIsRefused;
begin
  Expect<Boolean>(ParseRaises('{')).ToBe(True);
  Expect<Boolean>(ParseRaises('{ {}')).ToBe(True);
  Expect<Boolean>(ParseRaises('{} {')).ToBe(True);
  Expect<Boolean>(ParseRaises('{ 1;')).ToBe(True);
end;

begin
  TestRunnerProgram.AddSuite(TTestBlockStatementList.Create('Block statement list'));
  RunGocciaTests;

  ExitCode := TestResultToExitCode;
end.
