program Goccia.FFI.ABI.Test;

{$I Goccia.inc}

uses
  TestingPascalLibrary,

  Goccia.FFI.ABI,
  Goccia.FFI.Types;

type
  TFFIABITests = class(TTestSuite)
  private
    procedure ExpectPlacement(const APlan: TGocciaFFICompiledSignature;
      const AArgumentIndex, APlacementIndex: Integer;
      const AKind: TGocciaFFIPlacementKind;
      const ARegisterIndex, AStackOffset: Integer);
    procedure TestMixedScalarClassification;
    procedure TestHighArityPlacement;
    procedure TestI386StackSize;
    procedure TestWin64VariadicFloatMirroring;
    procedure ExpectSpilledSmallAggregates(const AABI: TGocciaFFIABI;
      const AHFAOffset, ALastOffset, AStackSize: Integer);
    procedure TestDarwinARM64SpilledSmallAggregates;
    procedure TestOtherARM64SpilledSmallAggregates;
    procedure TestDarwinARM64VariadicTailPlacement;
    procedure TestDarwinARM64VariadicTailAfterFixedStackArgument;
    procedure TestWinARM64VariadicUsesIntegerRegisters;
    procedure TestWinARM64VariadicSplitsAcrossX7;
    procedure TestWinARM64VariadicSplitsPartialSlot;
    procedure TestWinARM64VariadicLargeAggregateByPointer;
  public
    procedure SetupTests; override;
  end;

procedure TFFIABITests.SetupTests;
begin
  Test('mixed scalar arguments are classified independently',
    TestMixedScalarClassification);
  Test('high arity arguments spill through the ABI planner',
    TestHighArityPlacement);
  Test('i386 stack arguments take up what a stdcall function removes',
    TestI386StackSize);
  Test('Win64 variadic floats are mirrored into integer registers',
    TestWin64VariadicFloatMirroring);
  Test('Darwin ARM64 small aggregates start at eight-byte stack slots',
    TestDarwinARM64SpilledSmallAggregates);
  Test('Linux and Windows ARM64 stack arguments all start at eight-byte slots',
    TestOtherARM64SpilledSmallAggregates);
  Test('Darwin ARM64 variadic tails use stack slots',
    TestDarwinARM64VariadicTailPlacement);
  Test('Darwin ARM64 variadic tails start at an eight-byte stack slot',
    TestDarwinARM64VariadicTailAfterFixedStackArgument);
  Test('Windows ARM64 variadic calls pass every argument in integer registers',
    TestWinARM64VariadicUsesIntegerRegisters);
  Test('Windows ARM64 variadic aggregates split between x7 and the stack',
    TestWinARM64VariadicSplitsAcrossX7);
  Test('Windows ARM64 variadic aggregates keep their size when split',
    TestWinARM64VariadicSplitsPartialSlot);
  Test('Windows ARM64 variadic aggregates over 16 bytes pass by pointer',
    TestWinARM64VariadicLargeAggregateByPointer);
end;

procedure TFFIABITests.ExpectPlacement(
  const APlan: TGocciaFFICompiledSignature;
  const AArgumentIndex, APlacementIndex: Integer;
  const AKind: TGocciaFFIPlacementKind;
  const ARegisterIndex, AStackOffset: Integer);
var
  Placement: TGocciaFFIPlacement;
begin
  Placement := APlan.Arguments[AArgumentIndex].Placements[APlacementIndex];
  Expect<Integer>(Ord(Placement.Kind)).ToBe(Ord(AKind));
  Expect<Integer>(Placement.RegisterIndex).ToBe(ARegisterIndex);
  Expect<Integer>(Placement.StackOffset).ToBe(AStackOffset);
end;

procedure TFFIABITests.TestMixedScalarClassification;
var
  Arguments: array[0..3] of TGocciaFFITypeDescriptor;
  ReturnType: TGocciaFFITypeDescriptor;
  Plan: TGocciaFFICompiledSignature;
  ABI: TGocciaFFIABI;
  I: Integer;
begin
  Arguments[0] := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
  Arguments[1] := TGocciaFFITypeDescriptor.CreateScalar(fftF32);
  Arguments[2] := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
  Arguments[3] := TGocciaFFITypeDescriptor.CreateScalar(fftF32);
  ReturnType := TGocciaFFITypeDescriptor.CreateScalar(fftVoid);
  try
    for ABI := Low(TGocciaFFIABI) to High(TGocciaFFIABI) do
    begin
      Plan := TGocciaFFICompiledSignature.Create(ABI, Arguments, ReturnType);
      try
        case ABI of
          fabiSysVX64:
          begin
            ExpectPlacement(Plan, 0, 0, fpkGPR, 0, 0);
            ExpectPlacement(Plan, 1, 0, fpkFPR, 0, 0);
            ExpectPlacement(Plan, 2, 0, fpkGPR, 1, 0);
            ExpectPlacement(Plan, 3, 0, fpkFPR, 1, 0);
          end;
          fabiWin64:
          begin
            ExpectPlacement(Plan, 0, 0, fpkGPR, 0, -1);
            ExpectPlacement(Plan, 1, 0, fpkFPR, 1, -1);
            ExpectPlacement(Plan, 2, 0, fpkGPR, 2, -1);
            ExpectPlacement(Plan, 3, 0, fpkFPR, 3, -1);
          end;
          fabiAAPCS64, fabiDarwinARM64, fabiWinARM64:
          begin
            ExpectPlacement(Plan, 0, 0, fpkGPR, 0, 0);
            ExpectPlacement(Plan, 1, 0, fpkFPR, 0, 0);
            ExpectPlacement(Plan, 2, 0, fpkGPR, 1, 0);
            ExpectPlacement(Plan, 3, 0, fpkFPR, 1, 0);
          end;
          fabiI386Win:
          begin
            ExpectPlacement(Plan, 0, 0, fpkStack, -1, 0);
            ExpectPlacement(Plan, 1, 0, fpkStack, -1, 4);
            ExpectPlacement(Plan, 2, 0, fpkStack, -1, 8);
            ExpectPlacement(Plan, 3, 0, fpkStack, -1, 12);
          end;
        end;
      finally
        Plan.Free;
      end;
    end;
  finally
    ReturnType.ReleaseReference;
    for I := 0 to High(Arguments) do
      Arguments[I].ReleaseReference;
  end;
end;

procedure TFFIABITests.TestHighArityPlacement;
var
  Arguments: array[0..8] of TGocciaFFITypeDescriptor;
  ReturnType: TGocciaFFITypeDescriptor;
  Plan: TGocciaFFICompiledSignature;
  ABI: TGocciaFFIABI;
  I: Integer;
begin
  for I := 0 to High(Arguments) do
    Arguments[I] := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
  ReturnType := TGocciaFFITypeDescriptor.CreateScalar(fftVoid);
  try
    for ABI := Low(TGocciaFFIABI) to High(TGocciaFFIABI) do
    begin
      Plan := TGocciaFFICompiledSignature.Create(ABI, Arguments, ReturnType);
      try
        case ABI of
          fabiSysVX64:
            ExpectPlacement(Plan, 8, 0, fpkStack, -1, 16);
          fabiWin64:
            ExpectPlacement(Plan, 8, 0, fpkStack, -1, 32);
          fabiAAPCS64, fabiDarwinARM64, fabiWinARM64:
            ExpectPlacement(Plan, 8, 0, fpkStack, -1, 0);
          fabiI386Win:
            ExpectPlacement(Plan, 8, 0, fpkStack, -1, 32);
        end;
      finally
        Plan.Free;
      end;
    end;
  finally
    ReturnType.ReleaseReference;
    for I := 0 to High(Arguments) do
      Arguments[I].ReleaseReference;
  end;
end;

procedure TFFIABITests.TestI386StackSize;

  // Takes over the references to the descriptors.
  function StackSizeOf(const AArguments: array of TGocciaFFITypeDescriptor;
    const AReturnType: TGocciaFFITypeDescriptor): Integer;
  var
    Plan: TGocciaFFICompiledSignature;
    I: Integer;
  begin
    Plan := TGocciaFFICompiledSignature.Create(fabiI386Win, AArguments,
      AReturnType);
    try
      Result := Plan.StackSize;
    finally
      Plan.Free;
    end;
    AReturnType.ReleaseReference;
    for I := 0 to High(AArguments) do
      AArguments[I].ReleaseReference;
  end;

  function Scalar(const AType: TGocciaFFIType): TGocciaFFITypeDescriptor;
  begin
    Result := TGocciaFFITypeDescriptor.CreateScalar(AType);
  end;

  function ArrayOf(const AType: TGocciaFFIType;
    const ACount: Integer): TGocciaFFITypeDescriptor;
  var
    Element: TGocciaFFITypeDescriptor;
  begin
    Element := Scalar(AType);
    Result := TGocciaFFITypeDescriptor.CreateArray(Element, ACount);
    Element.ReleaseReference;
  end;

begin
  Expect<Integer>(StackSizeOf([], Scalar(fftVoid))).ToBe(0);
  Expect<Integer>(StackSizeOf([Scalar(fftI8), Scalar(fftU16)],
    Scalar(fftI32))).ToBe(8);
  Expect<Integer>(StackSizeOf([Scalar(fftF64), Scalar(fftF32)],
    Scalar(fftF64))).ToBe(12);
  Expect<Integer>(StackSizeOf([Scalar(fftI32), Scalar(fftI64)],
    Scalar(fftVoid))).ToBe(12);
  Expect<Integer>(StackSizeOf([ArrayOf(fftU8, 5), Scalar(fftI32)],
    Scalar(fftVoid))).ToBe(12);
  // An aggregate of 8 bytes comes back in registers, a larger one through a
  // pointer that is an argument of its own.
  Expect<Integer>(StackSizeOf([Scalar(fftI32)], ArrayOf(fftI32, 2))).ToBe(4);
  Expect<Integer>(StackSizeOf([Scalar(fftI32)], ArrayOf(fftF64, 3))).ToBe(8);
end;

procedure TFFIABITests.TestWin64VariadicFloatMirroring;
var
  Arguments: array[0..1] of TGocciaFFITypeDescriptor;
  ReturnType: TGocciaFFITypeDescriptor;
  Plan: TGocciaFFICompiledSignature;
  I: Integer;
begin
  Arguments[0] := TGocciaFFITypeDescriptor.CreateScalar(fftF64);
  Arguments[1] := TGocciaFFITypeDescriptor.CreateScalar(fftF64);
  ReturnType := TGocciaFFITypeDescriptor.CreateScalar(fftVoid);
  try
    Plan := TGocciaFFICompiledSignature.Create(fabiWin64, Arguments,
      ReturnType, 1);
    try
      Expect<Integer>(Length(Plan.Arguments[0].Placements)).ToBe(2);
      ExpectPlacement(Plan, 0, 0, fpkFPR, 0, -1);
      ExpectPlacement(Plan, 0, 1, fpkGPR, 0, -1);
      Expect<Integer>(Length(Plan.Arguments[1].Placements)).ToBe(2);
      ExpectPlacement(Plan, 1, 0, fpkFPR, 1, -1);
      ExpectPlacement(Plan, 1, 1, fpkGPR, 1, -1);
    finally
      Plan.Free;
    end;
  finally
    ReturnType.ReleaseReference;
    for I := 0 to High(Arguments) do
      Arguments[I].ReleaseReference;
  end;
end;

{ Fills x0-x7 and d0-d7, then puts a u8 on the stack before each of: a struct of three u8, a struct of one i32, a
  struct of three i32, a union of three i32 and twelve u8, a struct of two f32 and nothing. Every ARM64 ABI has the
  first four aggregates and the u8 beside them at the same offsets; the caller says where the f32 pair and the last u8
  are, and how large the stack is. }
procedure TFFIABITests.ExpectSpilledSmallAggregates(const AABI: TGocciaFFIABI;
  const AHFAOffset, ALastOffset, AStackSize: Integer);
const
  FIRST_ON_STACK = 16;
  STACK_OFFSETS: array[0..8] of Integer = (0, 8, 16, 24, 32, 40, 56, 64, 80);
var
  Arguments: array[0..FIRST_ON_STACK + 10] of TGocciaFFITypeDescriptor;
  U8, I32, F32, ReturnType: TGocciaFFITypeDescriptor;
  Plan: TGocciaFFICompiledSignature;
  I: Integer;

  function Field(const AName: string; const AType: TGocciaFFITypeDescriptor): TGocciaFFIFieldDescriptor;
  begin
    Result.Name := AName;
    Result.TypeDescriptor := AType;
    Result.Offset := 0;
  end;

  function UnionOfArrays: TGocciaFFITypeDescriptor;
  var
    Ints, Bytes: TGocciaFFITypeDescriptor;
  begin
    Ints := TGocciaFFITypeDescriptor.CreateArray(I32, 3);
    Bytes := TGocciaFFITypeDescriptor.CreateArray(U8, 12);
    Result := TGocciaFFITypeDescriptor.CreateUnion([Field('ints', Ints), Field('bytes', Bytes)]);
    Ints.ReleaseReference;
    Bytes.ReleaseReference;
  end;

begin
  U8 := TGocciaFFITypeDescriptor.CreateScalar(fftU8);
  I32 := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
  F32 := TGocciaFFITypeDescriptor.CreateScalar(fftF32);
  for I := 0 to 7 do
  begin
    Arguments[I] := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
    Arguments[8 + I] := TGocciaFFITypeDescriptor.CreateScalar(fftF64);
  end;
  for I := 0 to 5 do
    Arguments[FIRST_ON_STACK + 2 * I] := TGocciaFFITypeDescriptor.CreateScalar(fftU8);
  Arguments[FIRST_ON_STACK + 1] := TGocciaFFITypeDescriptor.CreateStruct([Field('a', U8), Field('b', U8),
    Field('c', U8)]);
  Arguments[FIRST_ON_STACK + 3] := TGocciaFFITypeDescriptor.CreateStruct([Field('a', I32)]);
  Arguments[FIRST_ON_STACK + 5] := TGocciaFFITypeDescriptor.CreateStruct([Field('a', I32), Field('b', I32),
    Field('c', I32)]);
  Arguments[FIRST_ON_STACK + 7] := UnionOfArrays;
  Arguments[FIRST_ON_STACK + 9] := TGocciaFFITypeDescriptor.CreateStruct([Field('a', F32), Field('b', F32)]);
  ReturnType := TGocciaFFITypeDescriptor.CreateScalar(fftVoid);
  try
    Plan := TGocciaFFICompiledSignature.Create(AABI, Arguments, ReturnType);
    try
      for I := 0 to High(STACK_OFFSETS) do
      begin
        Expect<Integer>(Length(Plan.Arguments[FIRST_ON_STACK + I].Placements)).ToBe(1);
        ExpectPlacement(Plan, FIRST_ON_STACK + I, 0, fpkStack, -1, STACK_OFFSETS[I]);
      end;
      ExpectPlacement(Plan, FIRST_ON_STACK + 9, 0, fpkStack, -1, AHFAOffset);
      ExpectPlacement(Plan, FIRST_ON_STACK + 10, 0, fpkStack, -1, ALastOffset);
      Expect<Integer>(Plan.StackSize).ToBe(AStackSize);
    finally
      Plan.Free;
    end;
  finally
    ReturnType.ReleaseReference;
    for I := 0 to High(Arguments) do
      Arguments[I].ReleaseReference;
    F32.ReleaseReference;
    I32.ReleaseReference;
    U8.ReleaseReference;
  end;
end;

procedure TFFIABITests.TestDarwinARM64SpilledSmallAggregates;
begin
  // A struct of floating-point numbers and a scalar keep their own alignment.
  ExpectSpilledSmallAggregates(fabiDarwinARM64, 84, 92, 96);
end;

procedure TFFIABITests.TestOtherARM64SpilledSmallAggregates;
begin
  ExpectSpilledSmallAggregates(fabiAAPCS64, 88, 96, 112);
  ExpectSpilledSmallAggregates(fabiWinARM64, 88, 96, 112);
end;

procedure TFFIABITests.TestDarwinARM64VariadicTailPlacement;
var
  Arguments: array[0..2] of TGocciaFFITypeDescriptor;
  ReturnType: TGocciaFFITypeDescriptor;
  Plan: TGocciaFFICompiledSignature;
  I: Integer;
begin
  Arguments[0] := TGocciaFFITypeDescriptor.CreateScalar(fftF64);
  Arguments[1] := TGocciaFFITypeDescriptor.CreateScalar(fftF64);
  Arguments[2] := TGocciaFFITypeDescriptor.CreateScalar(fftI64);
  ReturnType := TGocciaFFITypeDescriptor.CreateScalar(fftVoid);
  try
    Plan := TGocciaFFICompiledSignature.Create(fabiDarwinARM64, Arguments,
      ReturnType, 1);
    try
      ExpectPlacement(Plan, 0, 0, fpkFPR, 0, 0);
      ExpectPlacement(Plan, 1, 0, fpkStack, -1, 0);
      ExpectPlacement(Plan, 2, 0, fpkStack, -1, 8);
      Expect<Integer>(Plan.StackSize).ToBe(16);
    finally
      Plan.Free;
    end;
  finally
    ReturnType.ReleaseReference;
    for I := 0 to High(Arguments) do
      Arguments[I].ReleaseReference;
  end;
end;

procedure TFFIABITests.TestDarwinARM64VariadicTailAfterFixedStackArgument;
const
  // where the i32 after each of Tails is
  NEXT_OFFSETS: array[0..7] of Integer = (16, 16, 16, 24, 32, 40, 16, 16);
var
  Arguments: array[0..10] of TGocciaFFITypeDescriptor;
  Tails: array[0..7] of TGocciaFFITypeDescriptor;
  U8, I32, F32, F64, ReturnType: TGocciaFFITypeDescriptor;
  Plan: TGocciaFFICompiledSignature;
  I: Integer;
begin
  U8 := TGocciaFFITypeDescriptor.CreateScalar(fftU8);
  I32 := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
  F32 := TGocciaFFITypeDescriptor.CreateScalar(fftF32);
  F64 := TGocciaFFITypeDescriptor.CreateScalar(fftF64);
  Tails[0] := I32;
  I32.AddReference;
  Tails[1] := TGocciaFFITypeDescriptor.CreateArray(U8, 3);
  Tails[2] := TGocciaFFITypeDescriptor.CreateArray(F32, 2);
  Tails[3] := TGocciaFFITypeDescriptor.CreateArray(I32, 3);
  // Three and four f64 are an HFA, passed by value. The last two go by pointer.
  Tails[4] := TGocciaFFITypeDescriptor.CreateArray(F64, 3);
  Tails[5] := TGocciaFFITypeDescriptor.CreateArray(F64, 4);
  Tails[6] := TGocciaFFITypeDescriptor.CreateArray(F64, 5);
  Tails[7] := TGocciaFFITypeDescriptor.CreateArray(I32, 5);
  ReturnType := TGocciaFFITypeDescriptor.CreateScalar(fftVoid);
  try
    // Nine fixed i32: the ninth takes the first four bytes of the stack.
    for I := 0 to High(Arguments) do
      Arguments[I] := I32;
    for I := 0 to High(Tails) do
    begin
      Arguments[9] := Tails[I];
      Plan := TGocciaFFICompiledSignature.Create(fabiDarwinARM64, Arguments,
        ReturnType, 9);
      try
        ExpectPlacement(Plan, 8, 0, fpkStack, -1, 0);
        Expect<Integer>(Length(Plan.Arguments[9].Placements)).ToBe(1);
        ExpectPlacement(Plan, 9, 0, fpkStack, -1, 8);
        Expect<Boolean>(Plan.Arguments[9].Indirect).ToBe(I >= 6);
        ExpectPlacement(Plan, 10, 0, fpkStack, -1, NEXT_OFFSETS[I]);
      finally
        Plan.Free;
      end;
    end;
  finally
    ReturnType.ReleaseReference;
    for I := 0 to High(Tails) do
      Tails[I].ReleaseReference;
    F64.ReleaseReference;
    F32.ReleaseReference;
    I32.ReleaseReference;
    U8.ReleaseReference;
  end;
end;

procedure TFFIABITests.TestWinARM64VariadicUsesIntegerRegisters;
var
  Arguments: array[0..3] of TGocciaFFITypeDescriptor;
  F64, ReturnType: TGocciaFFITypeDescriptor;
  Plan: TGocciaFFICompiledSignature;
  I: Integer;
begin
  F64 := TGocciaFFITypeDescriptor.CreateScalar(fftF64);
  // A fixed f64, a fixed i32, then a tail of an f64 and a two-double
  // aggregate, which AAPCS64 would treat as an HFA.
  Arguments[0] := F64;
  F64.AddReference;
  Arguments[1] := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
  Arguments[2] := F64;
  F64.AddReference;
  Arguments[3] := TGocciaFFITypeDescriptor.CreateArray(F64, 2);
  ReturnType := TGocciaFFITypeDescriptor.CreateScalar(fftF64);
  try
    Plan := TGocciaFFICompiledSignature.Create(fabiWinARM64, Arguments,
      ReturnType, 2);
    try
      ExpectPlacement(Plan, 0, 0, fpkGPR, 0, -1);
      ExpectPlacement(Plan, 1, 0, fpkGPR, 1, -1);
      Expect<Integer>(Plan.Arguments[1].Placements[0].Size).ToBe(4);
      ExpectPlacement(Plan, 2, 0, fpkGPR, 2, -1);
      Expect<Integer>(Length(Plan.Arguments[3].Placements)).ToBe(2);
      ExpectPlacement(Plan, 3, 0, fpkGPR, 3, -1);
      ExpectPlacement(Plan, 3, 1, fpkGPR, 4, -1);
      Expect<Integer>(Plan.Arguments[3].Placements[1].ValueOffset).ToBe(8);
      Expect<Integer>(Plan.GPRCount).ToBe(5);
      Expect<Integer>(Plan.FPRCount).ToBe(0);
      Expect<Integer>(Plan.StackSize).ToBe(0);
      // The return value still comes back in d0.
      Expect<Integer>(Ord(Plan.ReturnPlan.Placements[0].Kind))
        .ToBe(Ord(fpkFPR));
    finally
      Plan.Free;
    end;
    // The same signature without a variadic tail keeps AAPCS64 placement.
    Plan := TGocciaFFICompiledSignature.Create(fabiWinARM64, Arguments,
      ReturnType);
    try
      ExpectPlacement(Plan, 0, 0, fpkFPR, 0, 0);
      ExpectPlacement(Plan, 1, 0, fpkGPR, 0, 0);
      ExpectPlacement(Plan, 2, 0, fpkFPR, 1, 0);
      ExpectPlacement(Plan, 3, 0, fpkFPR, 2, 0);
      ExpectPlacement(Plan, 3, 1, fpkFPR, 3, 0);
    finally
      Plan.Free;
    end;
  finally
    ReturnType.ReleaseReference;
    for I := 0 to High(Arguments) do
      Arguments[I].ReleaseReference;
    F64.ReleaseReference;
  end;
end;

procedure TFFIABITests.TestWinARM64VariadicSplitsAcrossX7;
var
  Arguments: array[0..8] of TGocciaFFITypeDescriptor;
  F64, ReturnType: TGocciaFFITypeDescriptor;
  Plan: TGocciaFFICompiledSignature;
  I: Integer;
begin
  F64 := TGocciaFFITypeDescriptor.CreateScalar(fftF64);
  for I := 0 to 6 do
    Arguments[I] := TGocciaFFITypeDescriptor.CreateScalar(fftI64);
  Arguments[7] := TGocciaFFITypeDescriptor.CreateArray(F64, 2);
  Arguments[8] := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
  ReturnType := TGocciaFFITypeDescriptor.CreateScalar(fftVoid);
  try
    Plan := TGocciaFFICompiledSignature.Create(fabiWinARM64, Arguments,
      ReturnType, 1);
    try
      ExpectPlacement(Plan, 6, 0, fpkGPR, 6, -1);
      Expect<Integer>(Length(Plan.Arguments[7].Placements)).ToBe(2);
      ExpectPlacement(Plan, 7, 0, fpkGPR, 7, -1);
      Expect<Integer>(Plan.Arguments[7].Placements[0].ValueOffset).ToBe(0);
      Expect<Integer>(Plan.Arguments[7].Placements[0].Size).ToBe(8);
      ExpectPlacement(Plan, 7, 1, fpkStack, -1, 0);
      Expect<Integer>(Plan.Arguments[7].Placements[1].ValueOffset).ToBe(8);
      Expect<Integer>(Plan.Arguments[7].Placements[1].Size).ToBe(8);
      ExpectPlacement(Plan, 8, 0, fpkStack, -1, 8);
      Expect<Integer>(Plan.StackSize).ToBe(16);
    finally
      Plan.Free;
    end;
  finally
    ReturnType.ReleaseReference;
    for I := 0 to High(Arguments) do
      Arguments[I].ReleaseReference;
    F64.ReleaseReference;
  end;
end;

procedure TFFIABITests.TestWinARM64VariadicSplitsPartialSlot;
var
  Arguments: array[0..8] of TGocciaFFITypeDescriptor;
  I32, ReturnType: TGocciaFFITypeDescriptor;
  Plan: TGocciaFFICompiledSignature;
  I: Integer;
begin
  I32 := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
  for I := 0 to 6 do
    Arguments[I] := TGocciaFFITypeDescriptor.CreateScalar(fftI64);
  // A 12-byte aggregate starting in x7: eight bytes in x7, the last four in
  // the first stack slot, and the slot rounded up to 16 bytes.
  Arguments[7] := TGocciaFFITypeDescriptor.CreateArray(I32, 3);
  Arguments[8] := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
  ReturnType := TGocciaFFITypeDescriptor.CreateScalar(fftVoid);
  try
    Plan := TGocciaFFICompiledSignature.Create(fabiWinARM64, Arguments,
      ReturnType, 1);
    try
      Expect<Integer>(Length(Plan.Arguments[7].Placements)).ToBe(2);
      ExpectPlacement(Plan, 7, 0, fpkGPR, 7, -1);
      Expect<Integer>(Plan.Arguments[7].Placements[0].Size).ToBe(8);
      ExpectPlacement(Plan, 7, 1, fpkStack, -1, 0);
      Expect<Integer>(Plan.Arguments[7].Placements[1].ValueOffset).ToBe(8);
      Expect<Integer>(Plan.Arguments[7].Placements[1].Size).ToBe(4);
      ExpectPlacement(Plan, 8, 0, fpkStack, -1, 8);
      Expect<Integer>(Plan.Arguments[8].Placements[0].Size).ToBe(4);
      Expect<Integer>(Plan.StackSize).ToBe(16);
    finally
      Plan.Free;
    end;
  finally
    ReturnType.ReleaseReference;
    for I := 0 to High(Arguments) do
      Arguments[I].ReleaseReference;
    I32.ReleaseReference;
  end;
end;

procedure TFFIABITests.TestWinARM64VariadicLargeAggregateByPointer;
var
  Arguments: array[0..1] of TGocciaFFITypeDescriptor;
  F64, ReturnType: TGocciaFFITypeDescriptor;
  Plan: TGocciaFFICompiledSignature;
  I: Integer;
begin
  F64 := TGocciaFFITypeDescriptor.CreateScalar(fftF64);
  Arguments[0] := TGocciaFFITypeDescriptor.CreateScalar(fftI32);
  Arguments[1] := TGocciaFFITypeDescriptor.CreateArray(F64, 3);
  ReturnType := TGocciaFFITypeDescriptor.CreateScalar(fftVoid);
  try
    Plan := TGocciaFFICompiledSignature.Create(fabiWinARM64, Arguments,
      ReturnType, 1);
    try
      Expect<Boolean>(Plan.Arguments[1].Indirect).ToBe(True);
      Expect<Integer>(Length(Plan.Arguments[1].Placements)).ToBe(1);
      ExpectPlacement(Plan, 1, 0, fpkGPR, 1, -1);
      Expect<Integer>(Plan.Arguments[1].Placements[0].Size)
        .ToBe(SizeOf(Pointer));
      Expect<Integer>(Plan.ScratchSize).ToBe(32);
    finally
      Plan.Free;
    end;
  finally
    ReturnType.ReleaseReference;
    for I := 0 to High(Arguments) do
      Arguments[I].ReleaseReference;
    F64.ReleaseReference;
  end;
end;

begin
  TestRunnerProgram.AddSuite(TFFIABITests.Create('Goccia.FFI.ABI'));
  TestRunnerProgram.Run;

  ExitCode := TestResultToExitCode;
end.
