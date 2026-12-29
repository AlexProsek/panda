unit panda.Tests.cvArithmetic;

interface

uses
    panda.Nums
  , panda.Tests.NDATestCase
  , panda.cvMath
  , panda.cvArithmetic
  , SysUtils
  , Math
  ;

type
  TTestVectorMath = class(TNDATestCase)
  protected const
    stol = 1e-6;
    dtol = 1e-12;
  protected
    procedure CheckDot2x2(aCount: NativeInt);
  published
{$ifdef CPUX86}
    procedure MovDupI8;
{$endif}
    procedure AddVec1_Double;
    procedure AddVec3_Single;
    procedure AddVec3_Double;
    procedure AddVec4_Single;
    procedure AddVec4_Double;
    procedure AddVecInPlace_Single;
    procedure AddVecInPlace_bs2_Single;
    procedure SubVec3_Single;
    procedure SubVec8_Single;
    procedure AddScalarToVec1_Double;
    procedure AddScalarToVec2_Double;
    procedure AddScalarToVec3_Double;
    procedure AddScalarToVec3_Single;
    procedure AddScalarToVec4_Single;
    procedure AddScalarToVec5_Single;
    procedure AddScalarToVec2_Cmplx128;
    procedure SubScalarFromVec3_Single;
    procedure SubScalarFromVec5_Single;
    procedure SubFromScalarVec3_Single;
    procedure SubFromScalarVec6_Single;
    procedure SubFromScalarVec5_Single;
    procedure AddVecWithSat3_UInt8;
    procedure AddVecWithSat16_UInt8;
    procedure AddVecWithSat3_UInt16;
    procedure AddVecWithSat8_UInt16;
    procedure AddScalarWithSat3_UInt8;
    procedure AddScalarWithSat16_UInt8;
    procedure AddScalarWithSat3_UInt16;
    procedure AddScalarWithSat8_UInt16;
    procedure SubVecWithSat3_UInt8;
    procedure SubVecWithSat16_UInt8;
    procedure SubVecWithSat3_UInt16;
    procedure SubVecWithSat8_UInt16;
    procedure SubScalarWithSat3_UInt8;
    procedure SubScalarWithSat16_UInt8;
    procedure SubScalarWithSat3_UInt16;
    procedure SubScalarWithSat8_UInt16;
    procedure MulVec3_Double;
    procedure MulVec4_Double;
    procedure MulVec1_Cmplx64;
    procedure MulVec2_Cmplx64;
    procedure MulVec3_Cmplx64;
    procedure MulVec1_Cmplx128;
    procedure MulVec2_Cmplx128;
    procedure MulVec3_Cmplx128;
    procedure MulVec3ip_Cmplx128;
    procedure MulByScalar3_Single;
    procedure MulByScalar5_Single;
    procedure MulbyScalar1_Cmplx64;
    procedure MulbyScalar2_Cmplx64;
    procedure MulbyScalar1_Cmplx128;
    procedure MulbyScalar2_Cmplx128;
    procedure DivVec1_Cmplx128;
    procedure DivVec2_Cmplx128;
    procedure TestSatAdd_U8;
    procedure TestSatSub_U8;
    procedure TestMin_2U8;
    procedure TestMin_3U8;
    procedure TestMin_4U8;
    procedure TestMin_NU8;
    procedure TestMax_2U8;
    procedure TestVecMin_U8_6;
    procedure TestVecMin_U8_32;
    procedure TestVecMaxS_Single_3;
    procedure TestVecMaxS_Single_8;
    procedure TestVecMax_Single_3;
    procedure TestVecMax_Single_8;
    procedure TestVecMinMax_U8_3;
    procedure TestVecMinMax_U8_16;
    procedure TestVecClip_Single_3;
    procedure TestVecClip_Single_8;
    procedure TestScal_3_Single;
    procedure TestScal_8_Single;
    procedure TestScal_10_Single;
    procedure TestScal_3_Double;
    procedure TestScal_8_Double;
    procedure TestAXPY_1;
    procedure TestAXPY_3;
    procedure TestAXPY_4;
    procedure TestAXPY_5;
    procedure TestAXPY_6;
    procedure TestAXPY_3_Single;
    procedure TestAXPY_4_Single;
    procedure TestAXPY_6_Single;
  {$ifdef AVX}
    procedure TestAXPY_8_Single;
    procedure TestAXPY_9_Single;
  {$endif}
    procedure TestAXPY_A1;
    procedure TestAXPY_1_DblCmplx;
    procedure TestAXPY_2_DblCmplx;
    procedure TestDot4;
    procedure TestDot5;
    procedure TestDDot5_YStep2;
    procedure TestDot4_Single;
    procedure TestDot6_Single;
    procedure TestDot8_Single;
    procedure TestDot2_Cmplx;
    procedure TestDot2x2_0;
    procedure TestDot2x2_1;
    procedure TestDot2x2_2;
    procedure TestDot2x2_3;
    procedure TestDot2x2_4;
    procedure TestDot2x2_5;
    procedure TestDot2x2_6;
    procedure TestDot2x2_7;
    procedure TestDot2x2_19;
    procedure TestDot2x2_NegativeCount;
    procedure TestSCopy_4;
    procedure TestSCopy_5;
    procedure TestSCopyConst;
    procedure TestSCopy_3_Double;
    procedure TestSCopy_4_Double;
    procedure TestSCopy_5_Double;
    procedure TestDiff_Double;
    procedure TEstDiff3_Single;
    procedure TestDiff8_Single;
    procedure TestDiffWithStep_Single_2;
    procedure TestDiffWithStep_Single_4;
    procedure TestDiffWithStep_Single_6;
    procedure TestDiffWithStep_Single_8;
    procedure TestDiffWithStep_Double;
    procedure TestVecNeg_Single_3;
    procedure TestVecNeg_Single_8;
    procedure TestVecNeg_Single_9;
    procedure TestVecNeg_Double_3;
    procedure TestVecNeg_Double_8;
    procedure TestVecNeg_Double_9;
    procedure TestVecAbs_Single_3;
    procedure TestVecAbs_Single_8;
    procedure TestVecAbs_Cmplx128_3;
    procedure TestVecAnd_3;
    procedure TestVecAnd_4;
    procedure TestVecAnd_5;
    procedure TestVecAnd_8;
    procedure TestVecAnd_10;
    procedure TestVecAnd_16;
    procedure TestVecAnd_17;
    procedure TestVecOr_4;
    procedure TestVecOr_8;
    procedure TestVecOr_10;
    procedure TestVecNot_3;
    procedure TestVecNot_4;
    procedure TestVecNot_5;
    procedure TestVecNot_8;
    procedure TestVecNot_10;
    procedure TestVecNot_16;
    procedure TestVecNot_17;
    procedure TestVecBoolNot_3;
    procedure TestVecBoolNot_8;
    procedure TestVecBoolNot_10;
    procedure TestVecBoolNot_16;
    procedure TestVecBoolNot_17;
    procedure TestSQDiffs_Double_3;
    procedure TestSQDiffs_Double_4;
    procedure TestSQDiffs_Double_9;
    procedure TestSQDiffs_Single_3;
    procedure TestSQDiffs_Single_4;
    procedure TestSQDiffs_Single_9;
    procedure TestSqrEuclidDist_Single_3;
    procedure TestSqrEuclidDist_Single_8;
    procedure TestSqrEuclidDist_Double_3;
    procedure TestSqrEuclidDist_Double_8;
    procedure NormL1_Single_8;
    procedure NormL1_Single_10;
    procedure NormL2_Single_8;
    procedure NormL2_Single_10;
    procedure NormLInf_Single_8;
    procedure NormLInf_Single_10;
    procedure NormL1_Double_8;
    procedure NormL1_Double_10;
    procedure NormL2_Double_8;
    procedure NormL2_Double_10;
    procedure NormLInf_Double_8;
    procedure NormLInf_Double_10;
    procedure MixedScalar_Add;
    procedure MixedScalar_Subtract;
    procedure MixedScalar_SubtractFrom;
    procedure MixedScalar_Divide;
    procedure MixedScalarSignedZero;
    procedure ScaleDoubleCounts;
    procedure AddSubtractReversed_Single;
    procedure CopyReversed_Single;
    procedure DotReversed_Single;
    procedure DifferencesReversed_Single;
    procedure AddSubtractReversed_Double;
    procedure CopyReversed_Double;
    procedure DotReversed_Double;
    procedure DifferencesReversed_Double;
    procedure AccumReversed;
    procedure ComplexDivideInPlace;
  end;

implementation

type
  PSingle = System.PSingle;

{$region 'TTestVectorMath'}

{$ifdef CPUX86}
procedure _dup_I8_xmm0(value: Byte);
asm
  mov dl, al
  shl edx, 8
  mov dl, al
  mov ax, dx
  shl eax, 16
  mov ax, dx
  mov [esp - 4], eax
  mov [esp - 8], eax
  movddup xmm0, [esp - 8]
end;

procedure test(value: Byte);
asm
  call _dup_I8_xmm0
end;

procedure TTestVectorMath.MovDupI8;
begin
  test(27);
end;

{$endif}

procedure TTestVectorMath.AddVec1_Double;
var A, B, res: Double;
begin
  A := 1; B := 2; res := 0;
  VecAdd(PDouble(@A), @B, @res, 1);
  CheckEquals(3, res);
end;

procedure TTestVectorMath.AddVec3_Single;
const
  A: array [0..2] of Single = (1, 2, 3);
  B: array [0..2] of Single = (2, 4, 6);
var res: array [0..2] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecAdd(PSingle(@A[0]), @B[0], @res[0], 3);
  CheckEquals(3, res[0]);
  CheckEquals(6, res[1]);
  CheckEquals(9, res[2]);
end;

procedure TTestVectorMath.AddVec3_Double;
const
  A: array [0..2] of Double = (1, 2, 3);
  B: array [0..2] of Double = (2, 4, 6);
var res: array [0..2] of Double;
begin
  FillChar(res, SizeOf(res), 0);
  VecAdd(PDouble(@A[0]), @B[0], @res[0], 3);
  CheckEquals(3, res[0]);
  CheckEquals(6, res[1]);
  CheckEquals(9, res[2]);
end;

procedure TTestVectorMath.AddVec4_Single;
const
  A: array [0..3] of Single = (1, 2, 3, 4);
  B: array [0..3] of Single = (2, 4, 6, 8);
var res: array [0..3] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecAdd(PSingle(@A[0]), @B[0], @res[0], 4);
  CheckEquals(3, res[0]);
  CheckEquals(6, res[1]);
  CheckEquals(9, res[2]);
  CheckEquals(12, res[3]);
end;

procedure TTestVectorMath.AddVec4_Double;
const
  A: array [0..3] of Double = (1, 2, 3, 4);
  B: array [0..3] of Double = (2, 4, 6, 8);
var res: array [0..3] of Double;
begin
  FillChar(res, SizeOf(res), 0);
  VecAdd(PDouble(@A[0]), @B[0], @res[0], 4);
  CheckEquals(3, res[0]);
  CheckEquals(6, res[1]);
  CheckEquals(9, res[2]);
  CheckEquals(12, res[3]);
end;

procedure TTestVectorMath.AddVecInPlace_Single;
const
  A: array [0..3] of Single = (1, 2, 3, 4);
  B: array [0..3] of Single = (2, 4, 6, 8);
var res: array [0..3] of Single;
begin
  Move(A, res, SizeOf(A));
  VecAddInPlace(PSingle(@res[0]), PSingle(@B[0]), 1, 1, 4);
  CheckEquals(3, res[0]);
  CheckEquals(6, res[1]);
  CheckEquals(9, res[2]);
  CheckEquals(12, res[3]);
end;

procedure TTestVectorMath.AddVecInPlace_bs2_Single;
const
  A: array [0..3] of Single = (1, 2, 3, 4);
  B: array [0..7] of Single = (2, 0, 4, 0, 6, 0, 8, 0);
var res: array [0..3] of Single;
begin
  Move(A, res, SizeOf(A));
  VecAddInPlace(PSingle(@res[0]), PSingle(@B[0]), 1, 2, 4);
  CheckEquals(3, res[0]);
  CheckEquals(6, res[1]);
  CheckEquals(9, res[2]);
  CheckEquals(12, res[3]);
end;

procedure TTestVectorMath.SubVec3_Single;
const
  A: array [0..2] of Single = (2, 4, 6);
  B: array [0..2] of Single = (1, 2, 3);
var res: array [0..2] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecSub(PSingle(@A[0]), @B[0], @res[0], 3);
  CheckEquals(1, res[0]);
  CheckEquals(2, res[1]);
  CheckEquals(3, res[2]);
end;

procedure TTestVectorMath.SubVec8_Single;
const
  A: array [0..7] of Single = (2, 4, 6, 8, 10, 12, 14, 16);
  B: array [0..7] of Single = (1, 2, 3, 4,  5,  6,  7,  8);
var res: array [0..7] of Single;
    I: Integer;
begin
  FillChar(res, SizeOf(res), 0);
  VecSub(PSingle(@A[0]), @B[0], @res[0], 8);
  for I := 0 to High(res) do
    CheckEquals(I + 1, res[I], stol);
end;

procedure TTestVectorMath.AddScalarToVec1_Double;
var A, B, res: Double;
begin
  A := 1; B := 2; res := 0;
  VecAdd(PDouble(@A), B, @res, 1);
  CheckEquals(3, res);
end;

procedure TTestVectorMath.AddScalarToVec2_Double;
const
  A: array [0..1] of Double = (1, 2);
var res: array [0..1] of Double;
begin
  FillChar(res, SizeOf(res), 0);
  VecAdd(PDouble(@A[0]), 2, @res[0], 2);
  CheckEquals(3, res[0]);
  CheckEquals(4, res[1]);
end;

procedure TTestVectorMath.AddScalarToVec3_Double;
const
  A: array [0..2] of Double = (1, 2, 3);
var res: array [0..2] of Double;
begin
  FillChar(res, SizeOf(res), 0);
  VecAdd(PDouble(@A[0]), 2, @res[0], 3);
  CheckEquals(3, res[0]);
  CheckEquals(4, res[1]);
  CheckEquals(5, res[2]);
end;

procedure TTestVectorMath.AddScalarToVec3_Single;
const
  A: array [0..2] of Single = (1, 2, 3);
var res: array [0..2] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecAdd(PSingle(@A[0]), 2, @res[0], 3);
  CheckEquals(3, res[0]);
  CheckEquals(4, res[1]);
  CheckEquals(5, res[2]);
end;

procedure TTestVectorMath.AddScalarToVec4_Single;
const
  A: array [0..3] of Single = (1, 2, 3, 4);
var res: array [0..3] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecAdd(PSingle(@A[0]), 2, @res[0], 4);
  CheckEquals(3, res[0]);
  CheckEquals(4, res[1]);
  CheckEquals(5, res[2]);
  CheckEquals(6, res[3]);
end;

procedure TTestVectorMath.AddScalarToVec5_Single;
const
  A: array [0..4] of Single = (1, 2, 3, 4, 5);
var res: array [0..4] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecAdd(PSingle(@A[0]), 2, @res[0], 5);
  CheckEquals(3, res[0]);
  CheckEquals(4, res[1]);
  CheckEquals(5, res[2]);
  CheckEquals(6, res[3]);
  CheckEquals(7, res[4]);
end;

procedure TTestVectorMath.AddScalarToVec2_Cmplx128;
const
  A: array [0..1] of TCmplx128 = ((Re: 1; Im: 2), (Re: 2; Im: 1));
var res: array [0..1] of TCmplx128;
    B: TCmplx128;
begin
  FillChar(res,  SizeOf(res), 0);
  B.Init(3, 4);
  VecAdd(PCmplx128(@A[0]), B, @res[0], 2);
  CheckEquals(4, res[0].Re);
  CheckEquals(6, res[0].Im);
  CheckEquals(5, res[1].Re);
  CheckEquals(5, res[1].Im);
end;

procedure TTestVectorMath.SubScalarFromVec3_Single;
const
  A: array [0..2] of Single = (1, 2, 3);
var res: array [0..2] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecSub(PSingle(@A[0]), 2, @res[0], Length(A));
  CheckEquals(-1, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(1, res[2]);
end;

procedure TTestVectorMath.SubScalarFromVec5_Single;
const
  A: array [0..4] of Single = (1, 2, 3, 4, 5);
var res: array [0..4] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecSub(PSingle(@A[0]), 2, @res[0], Length(A));
  CheckEquals(-1, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(1, res[2]);
  CheckEquals(2, res[3]);
  CheckEquals(3, res[4]);
end;

procedure TTestVectorMath.SubFromScalarVec3_Single;
const
  A: array [0..2] of Single = (1, 2, 3);
var res: array [0..2] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecSub(2, PSingle(@A[0]), @res[0], Length(A));
  CheckEquals(1, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(-1, res[2]);
end;

procedure TTestVectorMath.SubFromScalarVec6_Single;
const
  A: array [0..3] of Single = (1, 2, 3, 4);
var res: array [0..3] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecSub(2, PSingle(@A[0]), @res[0], Length(A));
  CheckEquals(1, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(-1, res[2]);
  CheckEquals(-2, res[3]);
end;

procedure TTestVectorMath.SubFromScalarVec5_Single;
const
  A: array [0..4] of Single = (1, 2, 3, 4, 5);
var res: array [0..4] of Single;
begin
  FillChar(res, SizeOf(res), 0);
  VecSub(2, PSingle(@A[0]), @res[0], Length(A));
  CheckEquals(1, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(-1, res[2]);
  CheckEquals(-2, res[3]);
  CheckEquals(-3, res[4]);
end;

procedure TTestVectorMath.AddVecWithSat3_UInt8;
const A: array [0..2] of UInt8 = (1, 2, 3);
      B: array [0..2] of UInt8 = (253, 253, 253);
var res: array [0..2] of UInt8;
begin
  FillChar(res, SizeOf(res), 0);
  VecAddWithSat(PUInt8(@A[0]), @B[0], @res[0], 3);
  CheckEquals(254, res[0]);
  CheckEquals(255, res[1]);
  CheckEquals(255, res[2]);
end;

procedure TTestVectorMath.AddVecWithSat16_UInt8;
const
  A: array [0..15] of UInt8 = (1, 2, 3, 4, 5, 6, 7, 8, 0, 0, 0, 0, 0, 0, 0, 0);
  B: array [0..15] of UInt8 = (250, 250, 250, 250, 250, 250, 250, 250, 1, 2, 3, 4, 5, 6, 7, 8);
var res: array [0..15] of UInt8;
    I: Integer;
begin
  FillChar(res, SizeOf(res), 0);
  VecAddWithSat(PUInt8(@A[0]), @B[0], @res[0], 16);
  CheckEquals(251, res[0]);
  CheckEquals(252, res[1]);
  CheckEquals(253, res[2]);
  CheckEquals(254, res[3]);
  CheckEquals(255, res[4]);
  CheckEquals(255, res[5]);
  CheckEquals(255, res[6]);
  CheckEquals(255, res[7]);
  for I := 1 to 8 do
    CheckEquals(I, res[7 + I]);
end;

procedure TTestVectorMath.AddVecWithSat3_UInt16;
const A: array [0..2] of UInt16 = (1, 2, 3);
      B: array [0..2] of UInt16 = ($FFFD, $FFFD, $FFFD);
var res: array [0..2] of UInt16;
begin
  FillChar(res, SizeOf(res), 0);
  VecAddWithSat(PUInt16(@A[0]), @B[0], @res[0], 3);
  CheckEquals($FFFE, res[0]);
  CheckEquals($FFFF, res[1]);
  CheckEquals($FFFF, res[2]);
end;

procedure TTestVectorMath.AddVecWithSat8_UInt16;
const
  A: array [0..7] of UInt16 = (1, 2, 3, 4, 5, 6, 7, 8);
  B: array [0..7] of UInt16 = ($FFFB, $FFFB, $FFFB, $FFFB, $FFFB, $FFFB, $FFFB, $FFFB);
var res: array [0..7] of UInt16;
begin
  FillChar(res, SizeOf(res), 0);
  VecAddWithSat(PUInt16(@A[0]), @B[0], @res[0], 8);
  CheckEquals($FFFC, res[0]);
  CheckEquals($FFFD, res[1]);
  CheckEquals($FFFE, res[2]);
  CheckEquals($FFFF, res[3]);
  CheckEquals($FFFF, res[4]);
  CheckEquals($FFFF, res[5]);
  CheckEquals($FFFF, res[6]);
  CheckEquals($FFFF, res[7]);
end;

procedure TTestVectorMath.AddScalarWithSat3_UInt8;
const A: array [0..2] of UInt8 = (1, 2, 3);
var res: array [0..2] of UInt8;
begin
  FillChar(res, SizeOf(res), 0);
  VecAddWithSat(PUInt8(@A[0]), 253, @res[0], 3);
  CheckEquals(254, res[0]);
  CheckEquals(255, res[1]);
  CheckEquals(255, res[2]);
end;

procedure TTestVectorMath.AddScalarWithSat16_UInt8;
const
  A: array [0..15] of UInt8 = (1, 2, 3, 4, 5, 6, 7, 8, 0, 0, 0, 0, 0, 0, 0, 0);
var res: array [0..15] of UInt8;
    I: Integer;
begin
  FillChar(res, SizeOf(res), 0);
  VecAddWithSat(PUInt8(@A[0]), 250, @res[0], 16);
  CheckEquals(251, res[0]);
  CheckEquals(252, res[1]);
  CheckEquals(253, res[2]);
  CheckEquals(254, res[3]);
  CheckEquals(255, res[4]);
  CheckEquals(255, res[5]);
  CheckEquals(255, res[6]);
  CheckEquals(255, res[7]);
  for I := 1 to 8 do
    CheckEquals(250, res[7 + I]);
end;

procedure TTestVectorMath.AddScalarWithSat3_UInt16;
const A: array [0..2] of UInt16 = (1, 2, 3);
var res: array [0..2] of UInt16;
begin
  FillChar(res, SizeOf(res), 0);
  VecAddWithSat(PUInt16(@A[0]), $FFFD, @res[0], 3);
  CheckEquals($FFFE, res[0]);
  CheckEquals($FFFF, res[1]);
  CheckEquals($FFFF, res[2]);
end;

procedure TTestVectorMath.AddScalarWithSat8_UInt16;
const
  A: array [0..7] of UInt16 = (1, 2, 3, 4, 5, 6, 7, 8);
var res: array [0..7] of UInt16;
begin
  FillChar(res, SizeOf(res), 0);
  VecAddWithSat(PUInt16(@A[0]), $FFFB, @res[0], 8);
  CheckEquals($FFFC, res[0]);
  CheckEquals($FFFD, res[1]);
  CheckEquals($FFFE, res[2]);
  CheckEquals($FFFF, res[3]);
  CheckEquals($FFFF, res[4]);
  CheckEquals($FFFF, res[5]);
  CheckEquals($FFFF, res[6]);
  CheckEquals($FFFF, res[7]);
end;

procedure TTestVectorMath.SubVecWithSat3_UInt8;
const A: array [0..2] of UInt8 = (1, 2, 3);
      B: array [0..2] of UInt8 = (2, 2, 2);
var res: array [0..2] of UInt8;
begin
  FillChar(res, SizeOf(res), 0);
  VecSubWithSat(PUInt8(@A[0]), @B[0], @res[0], 3);
  CheckEquals(0, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(1, res[2]);
end;

procedure TTestVectorMath.SubVecWithSat16_UInt8;
const
  A: array [0..15] of UInt8 = (1, 2, 3, 4, 5, 6, 7, 8, 0, 0, 0, 0, 0, 0, 0, 0);
  B: array [0..15] of UInt8 = (2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2);
var res: array [0..15] of UInt8;
    I: Integer;
begin
  FillChar(res, SizeOf(res), 0);
  VecSubWithSat(PUInt8(@A[0]), @B[0], @res[0], 16);
  CheckEquals(0, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(1, res[2]);
  CheckEquals(2, res[3]);
  CheckEquals(3, res[4]);
  CheckEquals(4, res[5]);
  CheckEquals(5, res[6]);
  CheckEquals(6, res[7]);
  for I := 1 to 8 do
    CheckEquals(0, res[7 + I]);
end;

procedure TTestVectorMath.SubVecWithSat3_UInt16;
const A: array [0..2] of UInt16 = (1, 2, 3);
      B: array [0..2] of UInt16 = (2, 2, 2);
var res: array [0..2] of UInt16;
begin
  FillChar(res, SizeOf(res), 0);
  VecSubWithSat(PUInt16(@A[0]), @B[0], @res[0], 3);
  CheckEquals(0, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(1, res[2]);
end;

procedure TTestVectorMath.SubVecWithSat8_UInt16;
const
  A: array [0..7] of UInt16 = (1, 2, 3, 4, 5, 6, 7, 8);
  B: array [0..7] of UInt16 = (3, 3, 3, 3, 3, 3, 3, 3);
var res: array [0..7] of UInt16;
begin
  FillChar(res, SizeOf(res), 0);
  VecSubWithSat(PUInt16(@A[0]), @B[0], @res[0], 8);
  CheckEquals(0, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(0, res[2]);
  CheckEquals(1, res[3]);
  CheckEquals(2, res[4]);
  CheckEquals(3, res[5]);
  CheckEquals(4, res[6]);
  CheckEquals(5, res[7]);
end;

procedure TTestVectorMath.SubScalarWithSat3_UInt8;
const A: array [0..2] of UInt8 = (1, 2, 3);
var res: array [0..2] of UInt8;
begin
  FillChar(res, SizeOf(res), 0);
  VecSubWithSat(PUInt8(@A[0]), 2, @res[0], 3);
  CheckEquals(0, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(1, res[2]);
end;

procedure TTestVectorMath.SubScalarWithSat16_UInt8;
const
  A: array [0..15] of UInt8 = (1, 2, 3, 4, 5, 6, 7, 8, 0, 0, 0, 0, 0, 0, 0, 0);
var res: array [0..15] of UInt8;
    I: Integer;
begin
  FillChar(res, SizeOf(res), 0);
  VecSubWithSat(PUInt8(@A[0]), 3, @res[0], 16);
  CheckEquals(0, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(0, res[2]);
  CheckEquals(1, res[3]);
  CheckEquals(2, res[4]);
  CheckEquals(3, res[5]);
  CheckEquals(4, res[6]);
  CheckEquals(5, res[7]);
  for I := 1 to 8 do
    CheckEquals(0, res[7 + I]);
end;

procedure TTestVectorMath.SubScalarWithSat3_UInt16;
const A: array [0..2] of UInt16 = (1, 2, 3);
var res: array [0..2] of UInt16;
begin
  FillChar(res, SizeOf(res), 0);
  VecSubWithSat(PUInt16(@A[0]), 2, @res[0], 3);
  CheckEquals(0, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(1, res[2]);
end;

procedure TTestVectorMath.SubScalarWithSat8_UInt16;
const
  A: array [0..7] of UInt16 = (1, 2, 3, 4, 5, 6, 7, 8);
var res: array [0..7] of UInt16;
begin
  FillChar(res, SizeOf(res), 0);
  VecSubWithSat(PUInt16(@A[0]), 3, @res[0], 8);
  CheckEquals(0, res[0]);
  CheckEquals(0, res[1]);
  CheckEquals(0, res[2]);
  CheckEquals(1, res[3]);
  CheckEquals(2, res[4]);
  CheckEquals(3, res[5]);
  CheckEquals(4, res[6]);
  CheckEquals(5, res[7]);
end;

procedure TTestVectorMath.MulVec3_Double;
var a, b, c: TArray<Double>;
    I: Integer;
begin
  a := TArray<Double>.Create(1, 2, 3);
  b := TArray<Double>.Create(4, 5, 6);
  SetLength(c, Length(a));

  VecMul(PDouble(a), PDouble(b), PDouble(c), Length(a));

  for I := 0 to High(a) do
    CheckEquals(a[I]*b[I], c[I], dtol);
end;

procedure TTestVectorMath.MulVec4_Double;
var a, b, c: TArray<Double>;
    I: Integer;
begin
  a := TArray<Double>.Create(1, 2, 3, 4);
  b := TArray<Double>.Create(4, 5, 6, 7);
  SetLength(c, Length(a));

  VecMul(PDouble(a), PDouble(b), PDouble(c), Length(a));

  for I := 0 to High(a) do
    CheckEquals(a[I]*b[I], c[I], dtol);
end;

procedure TTestVectorMath.MulVec1_Cmplx64;
var a, b, c: TCmplx64;
begin
  a.Init(1, 2);
  b.Init(3, 4);
  VecMul(PCmplx64(@a), @b, @c, 1);
  CheckEquals(-5, c.Re, stol);
  CheckEquals(10, c.Im, stol);
end;

procedure TTestVectorMath.MulVec2_Cmplx64;
var a, b, c: array [0..1] of TCmplx64;
begin
  a[0].Init(1, 2);
  a[1].Init(3, 4);
  b[0].Init(3, 4);
  b[1].Init(5, 6);
  VecMul(PCmplx64(@a), @b, @c, 2);
  CheckEquals(-5, c[0].Re, stol);
  CheckEquals(10, c[0].Im, stol);
  CheckEquals(-9, c[1].Re, stol);
  CheckEquals(38, c[1].Im, stol);
end;

procedure TTestVectorMath.MulVec3_Cmplx64;
var a, b, c: array [0..2] of TCmplx64;
begin
  a[0].Init(1, 2);
  a[1].Init(3, 4);
  a[2].Init(5, 6);
  b[0].Init(3, 4);
  b[1].Init(5, 6);
  b[2].Init(7, 8);
  VecMul(PCmplx64(@a), @b, @c, 3);
  CheckEquals(-5,  c[0].Re, stol);
  CheckEquals(10,  c[0].Im, stol);
  CheckEquals(-9,  c[1].Re, stol);
  CheckEquals(38,  c[1].Im, stol);
  CheckEquals(-13, c[2].Re, stol);
  CheckEquals(82,  c[2].Im, stol);
end;

procedure TTestVectorMath.MulVec1_Cmplx128;
var a, b, c: TCmplx128;
begin
  a.Init(1, 2);
  b.Init(3, 4);
  VecMul(PCmplx128(@a), @b, @c, 1);
  CheckEquals(-5, c.Re, dtol);
  CheckEquals(10, c.Im, dtol);
end;

procedure TTestVectorMath.MulVec2_Cmplx128;
var a, b, c: array [0..1] of TCmplx128;
begin
  a[0].Init(1, 2);
  a[1].Init(3, 4);
  b[0].Init(3, 4);
  b[1].Init(5, 6);
  VecMul(PCmplx128(@a), @b, @c, 2);
  CheckEquals(-5, c[0].Re, dtol);
  CheckEquals(10, c[0].Im, dtol);
  CheckEquals(-9, c[1].Re, dtol);
  CheckEquals(38, c[1].Im, dtol);
end;

procedure TTestVectorMath.MulVec3_Cmplx128;
var a, b, c: array [0..2] of TCmplx128;
begin
  a[0].Init(1, 2);
  a[1].Init(3, 4);
  a[2].Init(5, 6);
  b[0].Init(3, 4);
  b[1].Init(5, 6);
  b[2].Init(7, 8);
  VecMul(PCmplx128(@a), @b, @c, 3);
  CheckEquals(-5,  c[0].Re, dtol);
  CheckEquals(10,  c[0].Im, dtol);
  CheckEquals(-9,  c[1].Re, dtol);
  CheckEquals(38,  c[1].Im, dtol);
  CheckEquals(-13, c[2].Re, dtol);
  CheckEquals(82,  c[2].Im, dtol);
end;

procedure TTestVectorMath.MulVec3ip_Cmplx128;
var a, b: array [0..2] of TCmplx128;
begin
  a[0].Init(1, 2);
  a[1].Init(3, 4);
  a[2].Init(5, 6);
  b[0].Init(3, 4);
  b[1].Init(5, 6);
  b[2].Init(7, 8);
  VecMul(PCmplx128(@a), @b, @b, 3);
  CheckEquals(-5,  b[0].Re, dtol);
  CheckEquals(10,  b[0].Im, dtol);
  CheckEquals(-9,  b[1].Re, dtol);
  CheckEquals(38,  b[1].Im, dtol);
  CheckEquals(-13, b[2].Re, dtol);
  CheckEquals(82,  b[2].Im, dtol);
end;

procedure TTestVectorMath.MulByScalar3_Single;
const
  A: array [0..2] of Single = (1, 2, 3);
var res: array [0..2] of Single;
begin
  VecMul(PSingle(@A[0]), 2, PSingle(@res[0]), Length(A));
  CheckEquals(2, res[0]);
  CheckEquals(4, res[1]);
  CheckEquals(6, res[2]);
end;

procedure TTestVectorMath.MulByScalar5_Single;
const
  A: array [0..4] of Single = (1, 2, 3, 4, 5);
var res: array [0..4] of Single;
begin
  VecMul(PSingle(@A[0]), 2, PSingle(@res[0]), Length(A));
  CheckEquals(2, res[0]);
  CheckEquals(4, res[1]);
  CheckEquals(6, res[2]);
  CheckEquals(8, res[3]);
  CheckEquals(10, res[4]);
end;

procedure TTestVectorMath.MulbyScalar1_Cmplx64;
var a, b, c: TCmplx64;
begin
  a.Init(1, 2);
  b.Init(3, 4);
  VecMul(PCmplx64(@a), b, @c, 1);
  CheckEquals(-5, c.Re, sTol);
  CheckEquals(10, c.Im, sTol);
end;

procedure TTestVectorMath.MulbyScalar2_Cmplx64;
var a, c: array [0..1] of TCmplx64;
    b: TCmplx64;
begin
  a[0].Init(1, 2);
  a[1].Init(2, 3);
  b.Init(4, 5);
  VecMul(PCmplx64(@a), b, @c, 2);
  CheckEquals(-6, c[0].Re, sTol);
  CheckEquals(13, c[0].Im, sTol);
  CheckEquals(-7, c[1].Re, sTol);
  CheckEquals(22, c[1].Im, sTol);
end;

procedure TTestVectorMath.MulbyScalar1_Cmplx128;
var a, b, c: TCmplx128;
begin
  a.Init(1, 2);
  b.Init(3, 4);
  VecMul(PCmplx128(@a), b, @c, 1);
  CheckEquals(-5, c.Re, dTol);
  CheckEquals(10, c.Im, dTol);
end;

procedure TTestVectorMath.MulbyScalar2_Cmplx128;
var a, c: array [0..1] of TCmplx128;
    b: TCmplx128;
begin
  a[0].Init(1, 2);
  a[1].Init(2, 3);
  b.Init(4, 5);
  VecMul(PCmplx128(@a), b, @c, 2);
  CheckEquals(-6, c[0].Re, dTol);
  CheckEquals(13, c[0].Im, dTol);
  CheckEquals(-7, c[1].Re, dTol);
  CheckEquals(22, c[1].Im, dTol);
end;

procedure TTestVectorMath.DivVec1_Cmplx128;
var a, b, c: TCmplx128;
begin
  a.Init(1, 2);
  b.Init(3, 4);
  VecDiv(PCmplx128(@a), @b, @c, 1);
  CheckEquals(0.44, c.Re, dTol);
  CheckEquals(0.08, c.Im, dTol);
end;

procedure TTestVectorMath.DivVec2_Cmplx128;
var a, b, c: array [0..1] of TCmplx128;
begin
  a[0].Init(1, 2);
  a[1].Init(3, 4);
  b[0].Init(3, 4);
  b[1].Init(5, 6);
  VecDiv(PCmplx128(@a), @b, @c, 2);
  CheckEquals(0.44, c[0].Re, dTol);
  CheckEquals(0.08, c[0].Im, dTol);
  CheckEquals(0.639344262295082,  c[1].Re, dTol);
  CheckEquals(0.0327868852459016, c[1].Im, dTol);
end;

procedure TTestVectorMath.TestSatAdd_U8;
var a, b, res: UInt8;
begin
  a := 250; b := 100;
  res := SatAdd_U8(a, b);
  CheckEquals(255, res);

  a:= 2; b := 3;
  res := SatAdd_U8(a, b);
  CheckEquals(5, res);

  a := 0; b := 255;
  res := SatAdd_U8(a, b);
  CheckEquals(255, res);
end;

procedure TTestVectorMath.TestSatSub_U8;
var a, b, res: UInt8;
begin
  a := 5; b := 2;
  res := SatSub_U8(a, b);
  CheckEquals(3, res);
  res := SatSub_U8(b, a);
  CheckEquals(0, res);

  a := 0; b := 255;
  res := SatSub_U8(a, b);
  CheckEquals(0, res);
  res := SatSub_U8(b, a);
  CheckEquals(255, res);
end;

procedure TTestVectorMath.TestMin_2U8;
var a, b, res: UInt8;
begin
  a := 5; b := 2;
  res := Min_2U8(a, b);
  CheckEquals(b, res);
  res := Min_2U8(b, a);
  CheckEquals(b, res);

  res := Min_2U8(a, a);
  CheckEquals(a, res);

  a := 0; b := 255;
  res := Min_2U8(a, b);
  CheckEquals(0, res);
  res := Min_2U8(b, a);
  CheckEquals(0, res);
end;

procedure TTestVectorMath.TestMin_3U8;
var a, b, c, res: UInt8;
begin
  a := 5; b := 2; c := 8;
  res := Min_3U8(a, b, c);
  CheckEquals(b, res);
  res := Min_3U8(a, c, b);
  CheckEquals(b, res);
  res := Min_3U8(b, a, c);
  CheckEquals(b, res);
  res := Min_3U8(b, c, a);
  CheckEquals(b, res);
  res := Min_3U8(c, a, b);
  CheckEquals(b, res);
  res := Min_3U8(c, b, a);
  CheckEquals(b, res);
end;

procedure TTestVectorMath.TestMin_4U8;
var a, b, c, d, res: UInt8;
begin
  a := 5; b := 2; c := 8; d:= 3;
  res := Min_4U8(a, b, c, d);
  CheckEquals(b, res);
  res := Min_4U8(a, c, b, d);
  CheckEquals(b, res);
  res := Min_4U8(b, a, c, d);
  CheckEquals(b, res);
  res := Min_4U8(b, c, a, d);
  CheckEquals(b, res);
  res := Min_4U8(c, a, b, d);
  CheckEquals(b, res);
  res := Min_4U8(c, b, a, d);
  CheckEquals(b, res);
  res := Min_4U8(d, a, b, c);
  CheckEquals(b, res);
  res := Min_4U8(a, d, c, b);
  CheckEquals(b, res);
  res := Min_4U8(a, b, d, c);
  CheckEquals(b, res);
  res := Min_4U8(b, c, d, a);
  CheckEquals(b, res);
end;

procedure TTestVectorMath.TestMin_NU8;
var x: TArray<UInt8>;
    res: UInt8;
begin
  x := TArray<UInt8>.Create(
    5, 4, 3, 2, 1, 2, 3, 4, 5, 6, 7, 8,
    7, 6, 5, 4, 3, 2
  );

  res := Min_NU8(PUInt8(x), 2);
  CheckEquals(4, res);

  res := Min_NU8(PUInt8(x), Length(x));
  CheckEquals(1, res);

  x[0] := 1; x[4] := 5;
  res := Min_NU8(PUInt8(x), Length(x));
  CheckEquals(1, res);

  x[0] := 5;
  res := Min_NU8(PUInt8(x), Length(x));
  CheckEquals(2, res);

  x[High(x)] := 1;
  res := Min_NU8(PUInt8(x), Length(x));
  CheckEquals(1, res);
end;

procedure TTestVectorMath.TestMax_2U8;
var a, b, res: UInt8;
begin
  a := 5; b := 2;
  res := Max_2U8(a, b);
  CheckEquals(a, res);
  res := Max_2U8(b, a);
  CheckEquals(a, res);
  res := Max_2U8(a, a);
  CheckEquals(a, res);
end;

procedure TTestVectorMath.TestVecMin_U8_6;
var x, y, res: TArray<Byte>;
begin
  x := TArray<Byte>.Create(1, 2, 3, 4, 5, 6);
  y := TArray<Byte>.Create(3, 1, 1, 5, 7, 2);
  SetLength(res, Length(x));

  VecMin(PUInt8(x), PUInt8(y), PUInt8(res), Length(x));

  CheckEquals([1, 1, 1, 4, 5, 2], res);
end;

procedure TTestVectorMath.testVecMin_U8_32;
var x, y, res: TArray<Byte>;
    I: Integer;
begin
  SetLength(x, 32);
  SetLength(y, 32);
  SetLength(res, 32);
  for I := 0 to High(x) do begin
    x[I] := I;
    y[I] := 32 * (I and 1);
  end;

  VecMin(PUInt8(x), PUInt8(y), PUInt8(res), Length(x));

  for I := 0 to High(res) do
    CheckEquals(Min(I, 32*(I and 1)), res[I]);
end;

procedure TTestVectorMath.TestVecMaxS_Single_3;
var x, res: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3);
  SetLength(res, Length(x));

  VecMax(2.5, PSingle(x), PSingle(res), Length(x));

  CheckEquals([2.5, 2.5, 3], res, stol);
end;

procedure TTestVectorMath.TestVecMaxS_Single_8;
var x, res: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6, 7, 8);
  SetLength(res, Length(x));

  VecMax(4, PSingle(x), PSingle(res), Length(x));

  CheckEquals([4, 4, 4, 4, 5, 6, 7, 8], res, stol);
end;

procedure TTestVectorMath.TestVecMax_Single_3;
var x, y, res: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3);
  y := TArray<Single>.Create(3, 2, 1);
  SetLength(res, Length(x));

  VecMax(PSingle(x), PSingle(y), PSingle(res), Length(x));

  CheckEquals([3, 2, 3], res, stol);
end;

procedure TTestVectorMath.TestVecMax_Single_8;
var x, y, res: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 4, 3, 2);
  y := TArray<Single>.Create(5, 4, 3, 2, 1, 2, 3, 4);
  SetLength(res, Length(x));

  VecMax(PSingle(x), PSingle(y), PSingle(res), Length(x));

  CheckEquals([5, 4, 3, 4, 5, 4, 3, 4], res, stol);
end;

procedure TTestVectorMath.TestVecMinMax_U8_3;
var x, y, mi, ma: TArray<Byte>;
begin
  x := TArray<Byte>.Create(1, 3, 6);
  y := TArray<Byte>.Create(5, 2, 1);
  SetLength(mi, Length(x));
  SetLength(ma, Length(y));

  VecMinMax(PUInt8(x), PUInt8(y), PUInt8(mi), PUInt8(ma), Length(x));

  CheckEquals([1, 2, 1], mi);
  CheckEquals([5, 3, 6], ma);
end;

procedure TTestVectorMath.TestVecMinMax_U8_16;
var x, y, mi, ma: TArray<Byte>;
begin
  x := TArray<Byte>.Create(1,   2,  3,  4,  5,  6,  7, 8, 9, 10, 11, 12, 13, 14, 15, 16);
  y := TArray<Byte>.Create(16, 15, 14, 13, 12, 11, 10, 9, 8,  7,  6,  5,  4,  3,  2,  1);
  SetLength(mi, Length(x));
  SetLength(ma, Length(y));

  VecMinMax(PUInt8(x), PUInt8(y), PUInt8(mi), PUInt8(ma), Length(x));

  CheckEquals([1,   2,  3,  4,  5,  6,  7, 8, 8, 7,   6,  5,  4,  3,  2,  1], mi);
  CheckEquals([16, 15, 14, 13, 12, 11, 10, 9, 9, 10, 11, 12, 13, 14, 15, 16], ma);
end;

procedure TTestVectorMath.TestVecClip_Single_3;
var x: TArray<Single>;
begin
  x := TArray<Single>.Create(0, 2, 4);
  VecClip(PSingle(x), Length(x), 1, 3);
  CheckEquals([1, 2, 3], x, stol);
end;

procedure TTestVectorMath.TestVecClip_Single_8;
var x: TArray<Single>;
begin
  x := TArray<Single>.Create(0, 2, 4, 3, 1, 0, 2, 4);
  VecClip(PSingle(x), Length(x), 1, 3);
  CheckEquals([1, 2, 3, 3, 1, 1, 2, 3], x, stol);
end;

procedure TTestVectorMath.TestScal_3_Single;
var src: TArray<Single>;
begin
  src := TArray<Single>.Create(1, 2, 3);
  sscal(PSingle(src), 3, 2);
  CheckEquals(2, src[0], stol);
  CheckEquals(4, src[1], stol);
  CheckEquals(6, src[2], stol);
end;

procedure TTestVectorMath.TestScal_8_Single;
const c: array [0..7] of Single = (1, 2, 3, 4, 5, 6, 7, 8);
var src: array [0..7] of Single;
    I, count: Integer;
begin
  count := Length(c);
  Move(c, src, count * SizeOf(Single));
  sscal(PSingle(@src[0]), count, 2);
  for I := 0 to count - 1 do
    CheckEquals(2 * c[I], src[I], stol);
end;

procedure TTestVectorMath.TestScal_10_Single;
const c: array [0..9] of Single = (1, 2, 3, 4, 5, 6, 7, 8, 9, 10);
var src: array [0..9] of Single;
    I, count: Integer;
begin
  count := Length(c);
  Move(c, src, count * SizeOf(Single));
  sscal(PSingle(@src[0]), count, 2);
  for I := 0 to count - 1 do
    CheckEquals(2 * c[I], src[I], stol);
end;

procedure TTestVectorMath.TestScal_3_Double;
var src: TArray<Double>;
begin
  src := TArray<Double>.Create(1, 2, 3);
  dscal(PDouble(src), 3, 2);
  CheckEquals(2, src[0], dtol);
  CheckEquals(4, src[1], dtol);
  CheckEquals(6, src[2], dtol);
end;

procedure TTestVectorMath.TestScal_8_Double;
const c: array [0..7] of Double = (1, 2, 3, 4, 5, 6, 7, 8);
var src: array [0..7] of Double;
    I, count: Integer;
begin
  count := Length(c);
  Move(c, src, count * SizeOf(Double));
  dscal(PDouble(@src[0]), count, 2);
  for I := 0 to count - 1 do
    CheckEquals(2 * c[I], src[I], dtol);
end;

procedure TTestVectorMath.TestAXPY_1;
var x, y: TArray<Double>;
begin
  x := TArray<Double>.Create(1);
  y := TArray<Double>.Create(3);
  axpy(2, PDouble(x), PDouble(y), 1);
  CheckEquals(5, y[0]);
end;

procedure TTestVectorMath.TestAXPY_3;
var x, y: TArray<Double>;
begin
  x := TArray<Double>.Create(1, 2, 3);
  y := TArray<Double>.Create(3, 4, 5);
  axpy(2, PDouble(x), PDouble(y), 3);
  CheckEquals(5, y[0]);
  CheckEquals(8, y[1]);
  CheckEquals(11, y[2]);
end;

procedure TTestVectorMath.TestAXPY_4;
var x, y: TArray<Double>;
begin
  x := TArray<Double>.Create(1, 2, 3, 4);
  y := TArray<Double>.Create(3, 4, 5, 6);
  axpy(2, PDouble(x), PDouble(y), 4);
  CheckEquals(5, y[0]);
  CheckEquals(8, y[1]);
  CheckEquals(11, y[2]);
  CheckEquals(14, y[3]);
end;

procedure TTestVectorMath.TestAXPY_5;
var x, y: TArray<Double>;
begin
  x := TArray<Double>.Create(1, 2, 3, 4, 5);
  y := TArray<Double>.Create(3, 4, 5, 6, 7);
  axpy(2, PDouble(x), PDouble(y), 5);
  CheckEquals(5, y[0]);
  CheckEquals(8, y[1]);
  CheckEquals(11, y[2]);
  CheckEquals(14, y[3]);
  CheckEquals(17, y[4]);
end;

procedure TTestVectorMath.TestAXPY_6;
var x, y: TArray<Double>;
begin
  x := TArray<Double>.Create(1, 2, 3, 4, 5, 6);
  y := TArray<Double>.Create(3, 4, 5, 6, 7, 8);
  axpy(2, PDouble(x), PDouble(y), 6);
  CheckEquals(5, y[0]);
  CheckEquals(8, y[1]);
  CheckEquals(11, y[2]);
  CheckEquals(14, y[3]);
  CheckEquals(17, y[4]);
  CheckEquals(20, y[5]);
end;

procedure TTestVectorMath.TestAXPY_3_Single;
var x, y: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3);
  y := TArray<Single>.Create(3, 4, 5);
  axpy(2, PSingle(x), PSingle(y), 3);
  CheckEquals(5, y[0]);
  CheckEquals(8, y[1]);
  CheckEquals(11, y[2]);
end;

procedure TTestVectorMath.TestAXPY_4_Single;
var x, y: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4);
  y := TArray<Single>.Create(3, 4, 5, 6);
  axpy(2, PSingle(x), PSingle(y), 4);
  CheckEquals(5, y[0]);
  CheckEquals(8, y[1]);
  CheckEquals(11, y[2]);
  CheckEquals(14, y[3]);
end;

procedure TTestVectorMath.TestAXPY_6_Single;
var x, y: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6);
  y := TArray<Single>.Create(3, 4, 5, 6, 7, 8);
  axpy(2, PSingle(x), PSingle(y), 6);
  CheckEquals(5, y[0]);
  CheckEquals(8, y[1]);
  CheckEquals(11, y[2]);
  CheckEquals(14, y[3]);
  CheckEquals(17, y[4]);
  CheckEquals(20, y[5]);
end;

{$ifdef AVX}

procedure TTestVectorMath.TestAXPY_8_Single;
var x, y: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6, 7, 8);
  y := TArray<Single>.Create(3, 4, 5, 6, 7, 8, 9, 10);
  axpy(2, PSingle(x), PSingle(y), Length(x));
  CheckEquals(5, y[0]);
  CheckEquals(8, y[1]);
  CheckEquals(11, y[2]);
  CheckEquals(14, y[3]);
  CheckEquals(17, y[4]);
  CheckEquals(20, y[5]);
  CheckEquals(23, y[6]);
  CheckEquals(26, y[7]);
end;

procedure TTestVectorMath.TestAXPY_9_Single;
var x, y: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6, 7, 8, 9);
  y := TArray<Single>.Create(3, 4, 5, 6, 7, 8, 9, 10,11);
  axpy(2, PSingle(x), PSingle(y), Length(x));
  CheckEquals(5, y[0]);
  CheckEquals(8, y[1]);
  CheckEquals(11, y[2]);
  CheckEquals(14, y[3]);
  CheckEquals(17, y[4]);
  CheckEquals(20, y[5]);
  CheckEquals(23, y[6]);
  CheckEquals(26, y[7]);
  CheckEquals(29, y[8]);
end;

{$endif}

procedure TTestVectorMath.TestAXPY_A1;
var x, y: TArray<Double>;
begin
  x := TArray<Double>.Create(1, 2, 3, 4, 5);
  y := TArray<Double>.Create(3, 4, 5, 6, 7);
  axpy(1, PDouble(x), PDouble(y), 5);
  CheckEquals(4, y[0]);
  CheckEquals(6, y[1]);
  CheckEquals(8, y[2]);
  CheckEquals(10, y[3]);
  CheckEquals(12, y[4]);
end;

procedure TTestVectorMath.TestAXPY_1_DblCmplx;
var x, y: TArray<TCmplx128>;
    a: TCmplx128;
begin
  a.Init(1, -1);
  SetLength(x, 1);
  SetLength(y, 1);
  x[0].Init(1, 1);
  y[0].Init(3, -1);

  axpy(a, PCmplx128(x), PCmplx128(y), 1);

  CheckEquals(5, y[0].Re);
  CheckEquals(-1, y[0].Im);
end;

procedure TTestVectorMath.TestAXPY_2_DblCmplx;
var x, y: TArray<TCmplx128>;
    a: TCmplx128;
begin
  a.Init(1, -1);
  SetLength(x, 2);
  SetLength(y, 2);
  x[0].Init(1, 1);
  x[1].Init(1, 2);
  y[0].Init(3, -1);
  y[1].Init(2, -1);

  axpy(a, PCmplx128(x), PCmplx128(y), 2);

  CheckEquals(5, y[0].Re);
  CheckEquals(-1, y[0].Im);
  CheckEquals(5, y[1].Re);
  CheckEquals(0, y[1].Im);
end;

procedure TTestVectorMath.TestDot4;
var x, y: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, 2, 3, 4);
  y := TArray<Double>.Create(3, 4, 5, 6);
  dot(PDouble(x), PDouble(y), 4, res);
  CheckEquals(50, res);
end;

procedure TTestVectorMath.TestDot5;
var x, y: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, 2, 3, 4, 5);
  y := TArray<Double>.Create(3, 4, 5, 6, 7);
  dot(PDouble(x), PDouble(y), 5, res);
  CheckEquals(85, res);
end;

procedure TTestVectorMath.TestDDot5_YStep2;
var x, y: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, 2, 3, 4, 5);
  y := TArray<Double>.Create(3, 0, 4, 0, 5, 0, 6, 0, 7, 0);
  res := ddot(5, PByte(x), SizeOf(Double), PByte(y), 2 * SizeOf(Double));
  CheckEquals(85, res);
end;

procedure TTestVectorMath.TestDot4_Single;
var x, y: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, 2, 3, 4);
  y := TArray<Single>.Create(3, 4, 5, 6);
  dot(PSingle(x), PSingle(y), 4, res);
  CheckEquals(50, res);
end;

procedure TTestVectorMath.TestDot6_Single;
var x, y: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6);
  y := TArray<Single>.Create(3, 4, 5, 6, 7, 8);
  dot(PSingle(x), PSingle(y), 6, res);
  CheckEquals(133, res);
end;

procedure TTestVectorMath.TestDot8_Single;
var x, y: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6, 7, 8);
  y := TArray<Single>.Create(3, 4, 5, 6, 7, 8, 9, 0);
  dot(PSingle(x), PSingle(y), 8, res);
  CheckEquals(196, res);
end;

procedure TTestVectorMath.TestDot2_Cmplx;
var x, y: TArray<TCmplx128>;
    res: TCmplx128;
begin
  SetLength(x, 2);
  SetLength(y, 2);
  x[0].Init(1, 2); x[1].Init(3, 4);
  y[0].Init(5, 6); y[1].Init(7, 8);
  dot(PCmplx128(x), PCmplx128(y), 2, res);
  CheckEquals(-18, res.Re, dtol);
  CheckEquals( 68, res.Im, dtol);
end;

procedure TTestVectorMath.CheckDot2x2(aCount: NativeInt);
var r00, r01, r10, r11: TArray<Double>;
    i, i00, i01, i10, i11: NativeInt;
    d00, d01, d10, d11, e00, e01, e10, e11: Double;

  function UnalignedOffset(const aData: TArray<Double>): NativeInt;
  begin
    if (NativeUInt(Pointer(aData)) and 31) = 0 then
      Result := 1
    else
      Result := 0;
  end;

begin
  SetLength(r00, aCount + 1);
  SetLength(r01, aCount + 1);
  SetLength(r10, aCount + 1);
  SetLength(r11, aCount + 1);
  i00 := UnalignedOffset(r00);
  i01 := UnalignedOffset(r01);
  i10 := UnalignedOffset(r10);
  i11 := UnalignedOffset(r11);
  for i := 0 to aCount - 1 do begin
    r00[i00 + i] := (i mod 5 - 2) * 0.5;
    r01[i01 + i] := (i mod 7 - 3) * 0.25;
    r10[i10 + i] := (i mod 3 - 1) * 2;
    r11[i11 + i] := (i mod 11 - 5) * 0.5;
  end;
  e00 := 0;
  e01 := 0;
  e10 := 0;
  e11 := 0;
  for i := 0 to aCount - 1 do begin
    e00 := e00 + r00[i00 + i] * r10[i10 + i];
    e01 := e01 + r00[i00 + i] * r11[i11 + i];
    e10 := e10 + r01[i01 + i] * r10[i10 + i];
    e11 := e11 + r01[i01 + i] * r11[i11 + i];
  end;

  dot2x2(@r00[i00], @r01[i01], @r10[i10], @r11[i11], aCount, d00, d01, d10, d11);

  CheckEquals(e00, d00, dtol);
  CheckEquals(e01, d01, dtol);
  CheckEquals(e10, d10, dtol);
  CheckEquals(e11, d11, dtol);
end;

procedure TTestVectorMath.TestDot2x2_0;
var d00, d01, d10, d11: Double;
begin
  d00 := 1;
  d01 := 2;
  d10 := 3;
  d11 := 4;

  dot2x2(nil, nil, nil, nil, 0, d00, d01, d10, d11);

  CheckEquals(0, d00, dtol);
  CheckEquals(0, d01, dtol);
  CheckEquals(0, d10, dtol);
  CheckEquals(0, d11, dtol);
end;

procedure TTestVectorMath.TestDot2x2_1;
begin
  CheckDot2x2(1);
end;

procedure TTestVectorMath.TestDot2x2_2;
var r00, r01, r10, r11: TArray<Double>;
    d00, d01, d10, d11, d: Double;
const N = 2;
begin
  r00 := TArray<Double>.Create(1, 2);
  r01 := TArray<Double>.Create(3, 4);
  r10 := TArray<Double>.Create(5, 6);
  r11 := TArray<Double>.Create(7, 8);

  dot2x2(PDouble(r00), PDouble(r01), PDouble(r10), PDouble(r11), N, d00, d01, d10, d11);

  dot(PDouble(r00), PDouble(r10), N, d);
  CheckEquals(d, d00, dtol);
  dot(PDouble(r00), PDouble(r11), N, d);
  CheckEquals(d, d01, dtol);
  dot(PDouble(r01), PDouble(r10), N, d);
  CheckEquals(d, d10, dtol);
  dot(PDouble(r01), PDouble(r11), N, d);
  CheckEquals(d, d11, dtol);
end;

procedure TTestVectorMath.TestDot2x2_3;
var r00, r01, r10, r11: TArray<Double>;
    d00, d01, d10, d11, d: Double;
const N = 3;
begin
  r00 := TArray<Double>.Create( 1,  2,  3);
  r01 := TArray<Double>.Create( 4,  5,  6);
  r10 := TArray<Double>.Create( 7,  8,  9);
  r11 := TArray<Double>.Create(10, 11, 12);

  dot2x2(PDouble(r00), PDouble(r01), PDouble(r10), PDouble(r11), N, d00, d01, d10, d11);

  dot(PDouble(r00), PDouble(r10), N, d);
  CheckEquals(d, d00, dtol);
  dot(PDouble(r00), PDouble(r11), N, d);
  CheckEquals(d, d01, dtol);
  dot(PDouble(r01), PDouble(r10), N, d);
  CheckEquals(d, d10, dtol);
  dot(PDouble(r01), PDouble(r11), N, d);
  CheckEquals(d, d11, dtol);
end;

procedure TTestVectorMath.TestDot2x2_4;
begin
  CheckDot2x2(4);
end;

procedure TTestVectorMath.TestDot2x2_5;
var r00, r01, r10, r11: TArray<Double>;
    d00, d01, d10, d11, d: Double;
const N = 5;
begin
  r00 := TArray<Double>.Create( 1,  2,  3,  4,  5);
  r01 := TArray<Double>.Create( 6,  7,  8,  9, 10);
  r10 := TArray<Double>.Create(11, 12, 13, 14, 15);
  r11 := TArray<Double>.Create(16, 17, 18, 19, 20);

  dot2x2(PDouble(r00), PDouble(r01), PDouble(r10), PDouble(r11), N, d00, d01, d10, d11);

  dot(PDouble(r00), PDouble(r10), N, d);
  CheckEquals(d, d00, dtol);
  dot(PDouble(r00), PDouble(r11), N, d);
  CheckEquals(d, d01, dtol);
  dot(PDouble(r01), PDouble(r10), N, d);
  CheckEquals(d, d10, dtol);
  dot(PDouble(r01), PDouble(r11), N, d);
  CheckEquals(d, d11, dtol);
end;

procedure TTestVectorMath.TestDot2x2_6;
begin
  CheckDot2x2(6);
end;

procedure TTestVectorMath.TestDot2x2_7;
begin
  CheckDot2x2(7);
end;

procedure TTestVectorMath.TestDot2x2_19;
begin
  CheckDot2x2(19);
end;

procedure TTestVectorMath.TestDot2x2_NegativeCount;
var d00, d01, d10, d11: Double;
begin
  ExpectedException := EArgumentOutOfRangeException;

  dot2x2(nil, nil, nil, nil, -1, d00, d01, d10, d11);
end;

procedure TTestVectorMath.TestSCopy_4;
var x, y: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6, 7, 8);
  SetLength(y, 4);
  scopy(PSingle(x), PSingle(y), 4, 2, 1);
  CheckEquals(1, y[0]);
  CheckEquals(3, y[1]);
  CheckEquals(5, y[2]);
  CheckEquals(7, y[3]);
end;

procedure TTestVectorMath.TestSCopy_5;
var x, y: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6, 7, 8, 9, 10);
  SetLength(y, 5);
  scopy(PSingle(x), PSingle(y), 5, 2, 1);
  CheckEquals(1, y[0]);
  CheckEquals(3, y[1]);
  CheckEquals(5, y[2]);
  CheckEquals(7, y[3]);
  CheckEquals(9, y[4]);
end;

procedure TTestVectorMath.TestSCopyConst;
var x, y: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6, 7, 8);
  SetLength(y, 4);
  scopy(PSingle(x), PSingle(y), 4, 0, 1);
  CheckEquals(1, y[0]);
  CheckEquals(1, y[1]);
  CheckEquals(1, y[2]);
  CheckEquals(1, y[3]);
end;

procedure TTestVectorMath.TestSCopy_3_Double;
var x, y: TArray<Double>;
begin
  x := TArray<Double>.Create(1, 2, 3, 4, 5, 6);
  SetLength(y, 3);
  dcopy(PDouble(x), PDouble(y), 3, 2, 1);
  CheckEquals(1, y[0]);
  CheckEquals(3, y[1]);
  CheckEquals(5, y[2]);
end;

procedure TTestVectorMath.TestSCopy_4_Double;
var x, y: TArray<Double>;
begin
  x := TArray<Double>.Create(1, 2, 3, 4, 5, 6, 7, 8);
  SetLength(y, 4);
  dcopy(PDouble(x), PDouble(y), 4, 2, 1);
  CheckEquals(1, y[0]);
  CheckEquals(3, y[1]);
  CheckEquals(5, y[2]);
  CheckEquals(7, y[3]);
end;

procedure TTestVectorMath.TestSCopy_5_Double;
var x, y: TArray<Double>;
begin
  x := TArray<Double>.Create(1, 2, 3, 4, 5, 6, 7, 8, 9, 10);
  SetLength(y, 5);
  dcopy(PDouble(x), PDouble(y), 5, 2, 1);
  CheckEquals(1, y[0]);
  CheckEquals(3, y[1]);
  CheckEquals(5, y[2]);
  CheckEquals(7, y[3]);
  CheckEquals(9, y[4]);
end;

procedure TTestVectorMath.TestDiff_Double;
var x, diffs: TArray<Double>;
begin
  x := TArray<Double>.Create(1, 2, 4, 7, 11);
  SetLength(diffs, Length(x) - 1);
  Differences(PDouble(x), PDouble(diffs), Length(x));
  CheckEquals(1, diffs[0]);
  CheckEquals(2, diffs[1]);
  CheckEquals(3, diffs[2]);
  CheckEquals(4, diffs[3]);
end;

procedure TTestVectorMath.TEstDiff3_Single;
var x, diffs: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 4, 7);
  SetLength(diffs, Length(x) - 1);
  Differences(PSingle(x), PSingle(diffs), Length(x));
  CheckEquals([1, 2, 3], diffs);
end;

procedure TTestVectorMath.TestDiff8_Single;
var x, diffs: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 4, 7, 11, 16, 22, 29, 37);
  SetLength(diffs, Length(x) - 1);
  Differences(PSingle(x), PSingle(diffs), Length(x));
  CheckEquals([1, 2, 3, 4, 5, 6, 7, 8], diffs);
end;

procedure TTestVectorMath.TestDiffWithStep_Single_2;
var x, diffs: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 2, 4, 7, 11);
  SetLength(diffs, 2);
  Differences(PSingle(x), PSingle(diffs), 2, 1, Length(x));
  CheckEquals(3, diffs[0]);
  CheckEquals(7, diffs[1]);
end;

procedure TTestVectorMath.TestDiffWithStep_Single_4;
var x, diffs: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 1, 2, 2, 4, 4, 7, 7, 11, 11);
  SetLength(diffs, 4);
  Differences(PSingle(x), PSingle(diffs), 2, 1, Length(x));
  CheckEquals(1, diffs[0]);
  CheckEquals(2, diffs[1]);
  CheckEquals(3, diffs[2]);
  CheckEquals(4, diffs[3]);
end;

procedure TTestVectorMath.TestDiffWithStep_Single_6;
var x, diffs: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 1, 2, 2, 4, 4, 7, 7, 11, 11, 16, 16, 22, 22);
  SetLength(diffs, 6);
  Differences(PSingle(x), PSingle(diffs), 2, 1, Length(x));
  CheckEquals(1, diffs[0]);
  CheckEquals(2, diffs[1]);
  CheckEquals(3, diffs[2]);
  CheckEquals(4, diffs[3]);
  CheckEquals(5, diffs[4]);
  CheckEquals(6, diffs[5]);
end;

procedure TTestVectorMath.TestDiffWithStep_Single_8;
var x, diffs: TArray<Single>;
begin
  x := TArray<Single>.Create(1, 1, 2, 2, 4, 4, 7, 7, 11, 11, 16, 16, 22, 22, 29, 29, 37, 37);
  SetLength(diffs, 8);
  Differences(PSingle(x), PSingle(diffs), 2, 1, Length(x));
  CheckEquals(1, diffs[0]);
  CheckEquals(2, diffs[1]);
  CheckEquals(3, diffs[2]);
  CheckEquals(4, diffs[3]);
  CheckEquals(5, diffs[4]);
  CheckEquals(6, diffs[5]);
  CheckEquals(7, diffs[6]);
  CheckEquals(8, diffs[7]);
end;

procedure TTestVectorMath.TestDiffWithStep_Double;
var x, diffs: TArray<Double>;
begin
  x := TArray<Double>.Create(1, 2, 4, 7, 11);
  SetLength(diffs, 2);
  Differences(PDouble(x), PDouble(diffs), 2, 1, Length(x));
  CheckEquals(3, diffs[0]);
  CheckEquals(7, diffs[1]);
end;

procedure TTestVectorMath.TestVecNeg_Single_3;
var x, y: TArray<Single>;
    I: Integer;
begin
  x := TArray<Single>.Create(1, -2, 3);
  SetLength(y, Length(x));
  VecNeg(PSingle(x), PSingle(y), Length(x));
  for I := 0 to High(x) do
    CheckEquals(-x[I], y[I], 1e-6);
end;

procedure TTestVectorMath.TestVecNeg_Single_8;
var x, y: TArray<Single>;
    I: Integer;
begin
  x := TArray<Single>.Create(1, -2, 3, 4, -5, 6, -7, 8);
  SetLength(y, Length(x));
  VecNeg(PSingle(x), PSingle(y), Length(x));
  for I := 0 to High(x) do
    CheckEquals(-x[I], y[I], 1e-6);
end;

procedure TTestVectorMath.TestVecNeg_Single_9;
var x, y: TArray<Single>;
    I: Integer;
begin
  x := TArray<Single>.Create(1, -2, 3, 4, -5, 6, -7, 8, 9);
  SetLength(y, Length(x));
  VecNeg(PSingle(x), PSingle(y), Length(x));
  for I := 0 to High(x) do
    CheckEquals(-x[I], y[I], 1e-6);
end;

procedure TTestVectorMath.TestVecNeg_Double_3;
var x, y: TArray<Double>;
    I: Integer;
begin
  x := TArray<Double>.Create(1, -2, 3);
  SetLength(y, Length(x));
  VecNeg(PDouble(x), PDouble(y), Length(x));
  for I := 0 to High(x) do
    CheckEquals(-x[I], y[I], dtol);
end;

procedure TTestVectorMath.TestVecNeg_Double_8;
var x, y: TArray<Double>;
    I: Integer;
begin
  x := TArray<Double>.Create(1, -2, 3, 4, -5, 6, -7, 8);
  SetLength(y, Length(x));
  VecNeg(PDouble(x), PDouble(y), Length(x));
  for I := 0 to High(x) do
    CheckEquals(-x[I], y[I], dtol);
end;

procedure TTestVectorMath.TestVecNeg_Double_9;
var x, y: TArray<Double>;
    I: Integer;
begin
  x := TArray<Double>.Create(1, -2, 3, 4, -5, 6, -7, 8, 9);
  SetLength(y, Length(x));
  VecNeg(PDouble(x), PDouble(y), Length(x));
  for I := 0 to High(x) do
    CheckEquals(-x[I], y[I], dtol);
end;

procedure TTestVectorMath.TestVecAbs_Single_3;
var x, y: TArray<Single>;
    I: Integer;
begin
  x := TArray<Single>.Create(1, -2, 3);
  SetLength(y, Length(x));
  VecAbs(PSingle(x), PSingle(y), Length(x));
  for I := 0 to High(x) do
    CheckEquals(Abs(x[I]), y[I], dtol);
end;

procedure TTestVectorMath.TestVecAbs_Single_8;
var x, y: TArray<Single>;
    I: Integer;
begin
  x := TArray<Single>.Create(1, -2, 3, 4, -5, 6, -7, 8);
  SetLength(y, Length(x));
  VecAbs(PSingle(x), PSingle(y), Length(x));
  for I := 0 to High(x) do
    CheckEquals(Abs(x[I]), y[I], 1e-6);
end;

procedure TTestVectorMath.TestVecAbs_Cmplx128_3;
var x: TArray<TCmplx128>;
    y: TArray<Double>;
    I: Integer;
begin
  x := TArray<TCmplx128>.Create(Cmplx(1, 2), Cmplx(3, -4), Cmplx(-1, 3));
  SetLength(y, Length(x));
  VecAbs(PCmplx128(x), PDouble(y), Length(x));
  for I := 0 to High(x) do
    CheckEquals(x[I].Abs, y[I], 1e-12);
end;

procedure TTestVectorMath.TestVecAnd_3;
var x, y, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12);
  y := TArray<Byte>.Create(1, 2, 4);
  SetLength(res, Length(x));
  VecAnd(PByte(x), PByte(y), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(x[I] and y[I], res[I]);
end;

procedure TTestVectorMath.TestVecAnd_4;
var x, y, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12, 24);
  y := TArray<Byte>.Create(1, 2, 4, 8);
  SetLength(res, Length(x));
  VecAnd(PByte(x), PByte(y), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(x[I] and y[I], res[I]);
end;

procedure TTestVectorMath.TestVecAnd_5;
var x, y, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12, 24, 48);
  y := TArray<Byte>.Create(1, 2, 4, 8, 16);
  SetLength(res, Length(x));
  VecAnd(PByte(x), PByte(y), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(x[I] and y[I], res[I]);
end;

procedure TTestVectorMath.TestVecAnd_8;
var x, y, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12, 24, 48, 96, 48, 24);
  y := TArray<Byte>.Create(1, 2,  4,  8, 16, 32, 16,  8);
  SetLength(res, Length(x));
  VecAnd(PByte(x), PByte(y), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(x[I] and y[I], res[I]);
end;

procedure TTestVectorMath.TestVecAnd_10;
var x, y, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12, 24, 48, 96, 48, 24, 12, 6);
  y := TArray<Byte>.Create(1, 2,  4,  8, 16, 32, 16,  8,  4, 2);
  SetLength(res, Length(x));
  VecAnd(PByte(x), PByte(y), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(x[I] and y[I], res[I]);
end;

procedure TTestVectorMath.TestVecAnd_16;
var x, y, res: TArray<Byte>;
    I: Integer;
begin                    //0  1   2   3   4   5   6   7   8  9  10  11  12  13  14  15
  x := TArray<Byte>.Create(3, 6, 12, 24, 48, 96, 48, 24, 12, 6,  3,  6, 12, 24, 48, 96);
  y := TArray<Byte>.Create(1, 2,  4,  8, 16, 32, 16,  8,  4, 2,  1,  2,  4,  8, 16, 32);
  SetLength(res, Length(x));
  VecAnd(PByte(x), PByte(y), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(x[I] and y[I], res[I]);
end;

procedure TTestVectorMath.TestVecAnd_17;
var x, y, res: TArray<Byte>;
    I: Integer;
begin                    //0  1   2   3   4   5   6   7   8  9  10  11  12  13  14  15  16
  x := TArray<Byte>.Create(3, 6, 12, 24, 48, 96, 48, 24, 12, 6,  3,  6, 12, 24, 48, 96, 48);
  y := TArray<Byte>.Create(1, 2,  4,  8, 16, 32, 16,  8,  4, 2,  1,  2,  4,  8, 16, 32, 16);
  SetLength(res, Length(x));
  VecAnd(PByte(x), PByte(y), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(x[I] and y[I], res[I]);
end;

procedure TTestVectorMath.TestVecOr_4;
var x, y, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(2, 4, 8, 16);
  y := TArray<Byte>.Create(1, 2, 4, 8);
  SetLength(res, Length(x));
  VecOr(PByte(x), PByte(y), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(x[I] or y[I], res[I]);
end;

procedure TTestVectorMath.TestVecOr_8;
var x, y, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12, 24, 48, 96, 48, 24);
  y := TArray<Byte>.Create(1, 2,  4,  8, 16, 32, 16,  8);
  SetLength(res, Length(x));
  VecOr(PByte(x), PByte(y), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(x[I] or y[I], res[I]);
end;

procedure TTestVectorMath.TestVecOr_10;
var x, y, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12, 24, 48, 96, 48, 24, 12, 6);
  y := TArray<Byte>.Create(1, 2,  4,  8, 16, 32, 16,  8,  4, 2);
  SetLength(res, Length(x));
  VecOr(PByte(x), PByte(y), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(x[I] or y[I], res[I]);
end;

procedure TTestVectorMath.TestVecNot_3;
var x, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12);
  SetLength(res, Length(x));
  VecNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(255 xor x[I], res[I]);
end;

procedure TTestVectorMath.TestVecNot_4;
var x, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12, 24);
  SetLength(res, Length(x));
  VecNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(255 xor x[I], res[I]);
end;

procedure TTestVectorMath.TestVecNot_5;
var x, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12, 24, 48);
  SetLength(res, Length(x));
  VecNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(255 xor x[I], res[I]);
end;

procedure TTestVectorMath.TestVecNot_8;
var x, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12, 24, 48, 96, 48, 24);
  SetLength(res, Length(x));
  VecNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(255 xor x[I], res[I]);
end;

procedure TTestVectorMath.TestVecNot_10;
var x, res: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Byte>.Create(3, 6, 12, 24, 48, 96, 48, 24, 12, 6);
  SetLength(res, Length(x));
  VecNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(255 xor x[I], res[I]);
end;

procedure TTestVectorMath.TestVecNot_16;
var x, res: TArray<Byte>;
    I: Integer;
begin                    //0  1   2   3   4   5   6   7   8  9  10  11  12  13  14  15
  x := TArray<Byte>.Create(3, 6, 12, 24, 48, 96, 48, 24, 12, 6,  3,  6, 12, 24, 48, 96);
  SetLength(res, Length(x));
  VecNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(255 xor x[I], res[I]);
end;

procedure TTestVectorMath.TestVecNot_17;
var x, res: TArray<Byte>;
    I: Integer;
begin                    //0  1   2   3   4   5   6   7   8  9  10  11  12  13  14  15  16
  x := TArray<Byte>.Create(3, 6, 12, 24, 48, 96, 48, 24, 12, 6,  3,  6, 12, 24, 48, 96, 48);
  SetLength(res, Length(x));
  VecNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(255 xor x[I], res[I]);
end;

procedure TTestVectorMath.TestVecBoolNot_3;
var x, res: TArray<Boolean>;
    I: Integer;
begin
  x := TArray<Boolean>.Create(True, False, True);
  SetLength(res, Length(x));
  VecBoolNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(not x[I], res[I]);
end;

procedure TTestVectorMath.TestVecBoolNot_8;
var x, res: TArray<Boolean>;
    I: Integer;
begin
  x := TArray<Boolean>.Create(True, False, True, False, False, True, False, True);
  SetLength(res, Length(x));
  VecBoolNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(not x[I], res[I]);
end;

procedure TTestVectorMath.TestVecBoolNot_10;
var x, res: TArray<Boolean>;
    I: Integer;
begin
  x := TArray<Boolean>.Create(True, False, True, False, False, True, False, True, True, False);
  SetLength(res, Length(x));
  VecBoolNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(not x[I], res[I]);
end;

procedure TTestVectorMath.TestVecBoolNot_16;
var x, res: TArray<Boolean>;
    I: Integer;
begin
  x := TArray<Boolean>.Create(
    True, False, True, False, True, False, True, False,
    False, True, False, True, False, True, False, True
  );
  SetLength(res, Length(x));
  VecBoolNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(not x[I], res[I]);
end;

procedure TTestVectorMath.TestVecBoolNot_17;
var x, res: TArray<Boolean>;
    I: Integer;
begin
  x := TArray<Boolean>.Create(
    True, False, True, False, True, False, True, False,
    False, True, False, True, False, True, False, True, False
  );
  SetLength(res, Length(x));
  VecBoolNot(PByte(x), PByte(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(not x[I], res[I]);
end;

procedure TTestVectorMath.TestSQDiffs_Double_3;
var x, y, res: TArray<Double>;
    I: Integer;
begin
  x := TArray<Double>.Create(2, 4, 8);
  y := TArray<Double>.Create(1, 2, 4);
  SetLength(res, Length(x));
  SQDiffs(PDouble(x), PDouble(y), PDouble(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(Sqr(x[I] - y[I]), res[I], dtol);
end;

procedure TTestVectorMath.TestSQDiffs_Double_4;
var x, y, res: TArray<Double>;
    I: Integer;
begin
  x := TArray<Double>.Create(2, 4, 8, -3);
  y := TArray<Double>.Create(1, 2, 4,  5);
  SetLength(res, Length(x));
  SQDiffs(PDouble(x), PDouble(y), PDouble(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(Sqr(x[I] - y[I]), res[I], dtol);
end;

procedure TTestVectorMath.TestSQDiffs_Double_9;
var x, y, res: TArray<Double>;
    I: Integer;
begin
  x := TArray<Double>.Create(2, 4, 8, -3, 3, 2, -5,  4, 8);
  y := TArray<Double>.Create(1, 2, 4,  5, 1, 6, -7, -2, 0);
  SetLength(res, Length(x));
  SQDiffs(PDouble(x), PDouble(y), PDouble(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(Sqr(x[I] - y[I]), res[I], dtol);
end;

procedure TTestVectorMath.TestSQDiffs_Single_3;
var x, y, res: TArray<Single>;
    I: Integer;
begin
  x := TArray<Single>.Create(2, 4, 8);
  y := TArray<Single>.Create(1, 2, 4);
  SetLength(res, Length(x));
  SQDiffs(PSingle(x), PSingle(y), PSingle(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(Sqr(x[I] - y[I]), res[I], stol);
end;

procedure TTestVectorMath.TestSQDiffs_Single_4;
var x, y, res: TArray<Single>;
    I: Integer;
begin
  x := TArray<Single>.Create(2, 4, 8, -3);
  y := TArray<Single>.Create(1, 2, 4,  5);
  SetLength(res, Length(x));
  SQDiffs(PSingle(x), PSingle(y), PSingle(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(Sqr(x[I] - y[I]), res[I], dtol);
end;

procedure TTestVectorMath.TestSQDiffs_Single_9;
var x, y, res: TArray<Single>;
    I: Integer;
begin
  x := TArray<Single>.Create(2, 4, 8, -3, 3, 2, -5,  4, 8);
  y := TArray<Single>.Create(1, 2, 4,  5, 1, 6, -7, -2, 0);
  SetLength(res, Length(x));
  SQDiffs(PSingle(x), PSingle(y), PSingle(res), Length(x));
  for I := 0 to High(res) do
    CheckEquals(Sqr(x[I] - y[I]), res[I], dtol);
end;

procedure TTestVectorMath.TestSqrEuclidDist_Single_3;
var x, y: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, 2, 3);
  y := TArray<Single>.Create(2, 4, 6);

  res := SquaredEuclideanDistance(PSingle(x), PSingle(y), Length(x));
  CheckEquals(14, res, stol);
end;

procedure TTestVectorMath.TestSqrEuclidDist_Single_8;
var x, y: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6, 7, 8);
  y := TArray<Single>.Create(2, 4, 6, 8, 10, 12, 14, 16);

  res := SquaredEuclideanDistance(PSingle(x), PSingle(y), Length(x));
  CheckEquals(204, res, stol);
end;

procedure TTestVectorMath.TestSqrEuclidDist_Double_3;
var x, y: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, 2, 3);
  y := TArray<Double>.Create(2, 4, 6);

  res := SquaredEuclideanDistance(PDouble(x), PDouble(y), Length(x));
  CheckEquals(14, res, dtol);
end;

procedure TTestVectorMath.TestSqrEuclidDist_Double_8;
var x, y: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, 2, 3, 4, 5, 6, 7, 8);
  y := TArray<Double>.Create(2, 4, 6, 8, 10, 12, 14, 16);

  res := SquaredEuclideanDistance(PDouble(x), PDouble(y), Length(x));
  CheckEquals(204, res, dtol);
end;

procedure TTestVectorMath.NormL1_Single_8;
var x: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, -2, 3, -4, 5, -6, 7, -8);

  res := NormL1(PSingle(x), Length(x));
  CheckEquals(36, res, stol);
end;

procedure TTestVectorMath.NormL1_Single_10;
var x: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, -2, 3, -4, 5, -6, 7, -8, 9, -10);

  res := NormL1(PSingle(x), Length(x));
  CheckEquals(55, res, stol);
end;

procedure TTestVectorMath.NormL2_Single_8;
var x: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, -2, 3, -4, 5, -6, 7, -8);

  res := NormL2(PSingle(x), Length(x));
  CheckEquals(2*Sqrt(51), res, stol);
end;

procedure TTestVectorMath.NormL2_Single_10;
var x: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, -2, 3, -4, 5, -6, 7, -8, 9, -10);

  res := NormL2(PSingle(x), Length(x));
  CheckEquals(Sqrt(385), res, stol);
end;

procedure TTestVectorMath.NormLInf_Single_8;
var x: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, -2, 3, -4, 5, -6, 7, -8);

  res := NormLInf(PSingle(x), Length(x));
  CheckEquals(8, res, stol);
end;

procedure TTestVectorMath.NormLInf_Single_10;
var x: TArray<Single>;
    res: Single;
begin
  x := TArray<Single>.Create(1, -2, 3, -4, 5, -6, 7, -8, 9, -10);

  res := NormLInf(PSingle(x), Length(x));
  CheckEquals(10, res, dtol);
end;

procedure TTestVectorMath.NormL1_Double_8;
var x: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, -2, 3, -4, 5, -6, 7, -8);

  res := NormL1(PDouble(x), Length(x));
  CheckEquals(36, res, dtol);
end;

procedure TTestVectorMath.NormL1_Double_10;
var x: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, -2, 3, -4, 5, -6, 7, -8, 9, -10);

  res := NormL1(PDouble(x), Length(x));
  CheckEquals(55, res, dtol);
end;

procedure TTestVectorMath.NormL2_Double_8;
var x: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, -2, 3, -4, 5, -6, 7, -8);

  res := NormL2(PDouble(x), Length(x));
  CheckEquals(2*Sqrt(51), res, dtol);
end;

procedure TTestVectorMath.NormL2_Double_10;
var x: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, -2, 3, -4, 5, -6, 7, -8, 9, -10);

  res := NormL2(PDouble(x), Length(x));
  CheckEquals(Sqrt(385), res, dtol);
end;

procedure TTestVectorMath.NormLInf_Double_8;
var x: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, -2, 3, -4, 5, -6, 7, -8);

  res := NormLInf(PDouble(x), Length(x));
  CheckEquals(8, res, dtol);
end;

procedure TTestVectorMath.NormLInf_Double_10;
var x: TArray<Double>;
    res: Double;
begin
  x := TArray<Double>.Create(1, -2, 3, -4, 5, -6, 7, -8, 9, -10);

  res := NormLInf(PDouble(x), Length(x));
  CheckEquals(10, res, dtol);
end;

procedure TTestVectorMath.MixedScalar_Add;
var source, dest: TBytes;
    pX, pY: PCmplx128;
    value, expected, numerator: TCmplx128;
    scalar: Double;
    count, I: Integer;
begin
  scalar := 3;
  numerator := Cmplx128(3,-2);
  SetLength(source, 1 + 6*cC128Sz);
  SetLength(dest, Length(source));
  pX := PCmplx128(@source[1]);
  pY := PCmplx128(@dest[1]);
  for count := 0 to 5 do begin
    FillChar(dest[0], Length(dest), $7F);
    for I := 0 to 5 do
      PCmplx128(PByte(pX) + I*cC128Sz)^ := Cmplx128(I + 1, 2*I - 1);

    VecAdd(pX, scalar, pY, count);

    for I := 0 to count - 1 do begin
      value := Cmplx128(I + 1, 2*I - 1);
      expected := Cmplx128(value.Re + scalar, value.Im);
      CheckEquals(expected, PCmplx128(PByte(pY) + I*cC128Sz)^, dTol);
      CheckEquals(value, PCmplx128(PByte(pX) + I*cC128Sz)^, 0);
    end;
    CheckEquals($7F, dest[0]);
    CheckEquals($7F, dest[1 + count*cC128Sz]);

    VecAdd(pX, scalar, pX, count);

    for I := 0 to count - 1 do begin
      value := Cmplx128(I + 1, 2*I - 1);
      expected := Cmplx128(value.Re + scalar, value.Im);
      CheckEquals(expected, PCmplx128(PByte(pX) + I*cC128Sz)^, dTol);
    end;
  end;
end;

procedure TTestVectorMath.MixedScalar_Subtract;
var source, dest: TBytes;
    pX, pY: PCmplx128;
    value, expected, numerator: TCmplx128;
    scalar: Double;
    count, I: Integer;
begin
  scalar := 3;
  numerator := Cmplx128(3,-2);
  SetLength(source, 1 + 6*SizeOf(TCmplx128));
  SetLength(dest, Length(source));
  pX := PCmplx128(@source[1]);
  pY := PCmplx128(@dest[1]);
  for count := 0 to 5 do begin
    FillChar(dest[0], Length(dest), $7F);
    for I := 0 to 5 do
      PCmplx128(PByte(pX) + I*SizeOf(TCmplx128))^ := Cmplx128(I + 1, 2*I - 1);

    VecSub(pX, scalar, pY, count);

    for I := 0 to count - 1 do begin
      value := Cmplx128(I + 1, 2*I - 1);
      expected := Cmplx128(value.Re - scalar, value.Im);
      CheckEquals(expected, PCmplx128(PByte(pY) + I*SizeOf(TCmplx128))^, dTol);
      CheckEquals(value, PCmplx128(PByte(pX) + I*SizeOf(TCmplx128))^, 0);
    end;
    CheckEquals($7F, dest[0]);
    CheckEquals($7F, dest[1 + count*SizeOf(TCmplx128)]);

    VecSub(pX, scalar, pX, count);

    for I := 0 to count - 1 do begin
      value := Cmplx128(I + 1, 2*I - 1);
      expected := Cmplx128(value.Re - scalar, value.Im);
      CheckEquals(expected, PCmplx128(PByte(pX) + I*SizeOf(TCmplx128))^, dTol);
    end;
  end;
end;

procedure TTestVectorMath.MixedScalar_SubtractFrom;
var source, dest: TBytes;
    pX, pY: PCmplx128;
    value, expected, numerator: TCmplx128;
    scalar: Double;
    count, I: Integer;
begin
  scalar := 3;
  numerator := Cmplx128(3,-2);
  SetLength(source, 1 + 6*cC128Sz);
  SetLength(dest, Length(source));
  pX := PCmplx128(@source[1]);
  pY := PCmplx128(@dest[1]);
  for count := 0 to 5 do begin
    FillChar(dest[0], Length(dest), $7F);
    for I := 0 to 5 do
      PCmplx128(PByte(pX) + I*cC128Sz)^ := Cmplx128(I + 1, 2*I - 1);

    VecSub(scalar, pX, pY, count);

    for I := 0 to count - 1 do begin
      value := Cmplx128(I + 1, 2*I - 1);
      expected := Cmplx128(scalar - value.Re, -value.Im);
      CheckEquals(expected, PCmplx128(PByte(pY) + I*cC128Sz)^, dTol);
      CheckEquals(value, PCmplx128(PByte(pX) + I*cC128Sz)^, 0);
    end;
    CheckEquals($7F, dest[0]);
    CheckEquals($7F, dest[1 + count*cC128Sz]);

    VecSub(scalar, pX, pX, count);

    for I := 0 to count - 1 do begin
      value := Cmplx128(I + 1, 2*I - 1);
      expected := Cmplx128(scalar - value.Re, -value.Im);
      CheckEquals(expected, PCmplx128(PByte(pX) + I*cC128Sz)^, dTol);
    end;
  end;
end;

procedure TTestVectorMath.MixedScalar_Divide;
var source, dest: TBytes;
    pX, pY: PCmplx128;
    value, expected, numerator: TCmplx128;
    scalar: Double;
    count, I: Integer;
begin
  scalar := 3;
  numerator := Cmplx128(3,-2);
  SetLength(source, 1 + 6*SizeOf(TCmplx128));
  SetLength(dest, Length(source));
  pX := PCmplx128(@source[1]);
  pY := PCmplx128(@dest[1]);
  for count := 0 to 5 do begin
    FillChar(dest[0], Length(dest), $7F);
    for I := 0 to 5 do
      PCmplx128(PByte(pX) + I*SizeOf(TCmplx128))^ := Cmplx128(I + 1, 2*I - 1);

    VecDiv(numerator, pX, pY, count);

    for I := 0 to count - 1 do begin
      value := Cmplx128(I + 1, 2*I - 1);
      expected := numerator / value;
      CheckEquals(expected, PCmplx128(PByte(pY) + I*SizeOf(TCmplx128))^, dTol);
      CheckEquals(value, PCmplx128(PByte(pX) + I*SizeOf(TCmplx128))^, 0);
    end;
    CheckEquals($7F, dest[0]);
    CheckEquals($7F, dest[1 + count*SizeOf(TCmplx128)]);

    VecDiv(numerator, pX, pX, count);

    for I := 0 to count - 1 do begin
      value := Cmplx128(I + 1, 2*I - 1);
      expected := numerator / value;
      CheckEquals(expected, PCmplx128(PByte(pX) + I*SizeOf(TCmplx128))^, dTol);
    end;
  end;
end;

procedure TTestVectorMath.MixedScalarSignedZero;
var x, y: TCmplx128;
    negativeZero: Double;
begin
  PUInt64(@negativeZero)^ := UInt64($8000000000000000);
  x := Cmplx128(3, negativeZero);

  VecAdd(PCmplx128(@x), Double(2), PCmplx128(@y), 1);

  CheckEquals(UInt64($8000000000000000), PUInt64(@y.Im)^);

  VecSub(PCmplx128(@x), Double(2), PCmplx128(@y), 1);

  CheckEquals(UInt64($8000000000000000), PUInt64(@y.Im)^);

  VecSub(Double(2), @x, @y, 1);

  CheckEquals(UInt64(0), PUInt64(@y.Im)^);
  CheckEquals(Cmplx128(3,negativeZero), x, 0);
end;

procedure TTestVectorMath.ScaleDoubleCounts;
var source, dest: TBytes;
    x, y: PDouble;
    count, I: Integer;
begin
  SetLength(source, 1 + 6*SizeOf(Double));
  SetLength(dest, Length(source));
  x := PDouble(@source[1]);
  y := PDouble(@dest[1]);
  for count := 0 to 5 do begin
    FillChar(dest[0], Length(dest), $7F);
    for I := 0 to 5 do
      PDouble(PByte(x) + I*SizeOf(Double))^ := I + 1;

    VecMul(x, Double(2.5), y, count);

    for I := 0 to count - 1 do
      CheckEquals(2.5*(I + 1), PDouble(PByte(y) + I*SizeOf(Double))^, 0);
    CheckEquals($7F, dest[1 + count*SizeOf(Double)]);

    VecMul(x, Double(2.5), x, count);

    for I := 0 to count - 1 do
      CheckEquals(2.5*(I + 1), PDouble(PByte(x) + I*SizeOf(Double))^, 0);
  end;
end;

procedure TTestVectorMath.AddSubtractReversed_Single;
var x: array[0..6] of Single;
    y: array[0..3] of Single;
    I: Integer;
begin
  for I := 0 to 6 do
    x[I] := 99;
  for I := 0 to 3 do begin
    x[2*I] := I + 1;
    y[I] := 10*(I + 1);
  end;

  VecAddInPlace(PSingle(@x[6]), PSingle(@y[0]), -2, 1, 4);

  CheckEquals(14, x[6], 0);
  CheckEquals(23, x[4], 0);
  CheckEquals(32, x[2], 0);
  CheckEquals(41, x[0], 0);
  CheckEquals(99, x[1], 0);

  VecSubInPlace(PSingle(@x[0]), PSingle(@y[3]), 2, -1, 4);

  for I := 0 to 3 do
    CheckEquals(I + 1, x[2*I], 0);
end;

procedure TTestVectorMath.CopyReversed_Single;
var x, y: array[0..8] of Single;
    I: Integer;
begin
  for I := 0 to 8 do begin
    x[I] := I + 1;
    y[I] := 99;
  end;

  scopy(@x[8], @y[8], 5, -2, -2);

  for I := 0 to 4 do
    CheckEquals(2*I + 1, y[2*I], 0);
  CheckEquals(99, y[1], 0);

  scopy(@x[4], @y[8], 5, 0, -2);

  for I := 0 to 4 do
    CheckEquals(5, y[2*I], 0);
end;

procedure TTestVectorMath.DotReversed_Single;
const Expected: array[3..5] of Integer = (38,50,55);
var x: array[0..8] of Single;
    y: array[0..4] of Single;
    count, I: Integer;
begin
  for I := 0 to 8 do
    x[I] := I + 1;
  for I := 0 to 4 do
    y[I] := I + 1;

  for count := 3 to 5 do
    CheckEquals(Expected[count],
      sdot(count, @x[8], -2*SizeOf(Single), @y[0], SizeOf(Single)), 0);

  CheckEquals(15, sdot(5, @x[0], 0, @y[4], -SizeOf(Single)), 0);
end;

procedure TTestVectorMath.DifferencesReversed_Single;
const x: array[0..8] of Single = (1,2,4,7,11,16,22,29,37);
var y: array[0..6] of Single;
    I: Integer;
begin
  for I := 0 to 6 do
    y[I] := 99;

  Differences(PSingle(@x[8]), PSingle(@y[6]), -2, -2, 9);

  CheckEquals(-15, y[6], 0);
  CheckEquals(-11, y[4], 0);
  CheckEquals(-7, y[2], 0);
  CheckEquals(-3, y[0], 0);
  CheckEquals(99, y[1], 0);
end;

procedure TTestVectorMath.AddSubtractReversed_Double;
var x: array[0..6] of Double;
    y: array[0..3] of Double;
    I: Integer;
begin
  for I := 0 to 6 do
    x[I] := 99;
  for I := 0 to 3 do begin
    x[2*I] := I + 1;
    y[I] := 10*(I + 1);
  end;

  VecAddInPlace(PDouble(@x[6]), PDouble(@y[0]), -2, 1, 4);

  CheckEquals(14, x[6], 0);
  CheckEquals(23, x[4], 0);
  CheckEquals(32, x[2], 0);
  CheckEquals(41, x[0], 0);
  CheckEquals(99, x[1], 0);

  VecSubInPlace(PDouble(@x[0]), PDouble(@y[3]), 2, -1, 4);

  for I := 0 to 3 do
    CheckEquals(I + 1, x[2*I], 0);
end;

procedure TTestVectorMath.CopyReversed_Double;
var x, y: array[0..8] of Double;
    I: Integer;
begin
  for I := 0 to 8 do begin
    x[I] := I + 1;
    y[I] := 99;
  end;

  dcopy(@x[8], @y[8], 5, -2, -2);

  for I := 0 to 4 do
    CheckEquals(2*I + 1, y[2*I], 0);
  CheckEquals(99, y[1], 0);

  dcopy(@x[4], @y[8], 5, 0, -2);

  for I := 0 to 4 do
    CheckEquals(5, y[2*I], 0);
end;

procedure TTestVectorMath.DotReversed_Double;
const Expected: array[3..5] of Integer = (38,50,55);
var x: array[0..8] of Double;
    y: array[0..4] of Double;
    count, I: Integer;
begin
  for I := 0 to 8 do
    x[I] := I + 1;
  for I := 0 to 4 do
    y[I] := I + 1;

  for count := 3 to 5 do
    CheckEquals(Expected[count],
      ddot(count, @x[8], -2*SizeOf(Double), @y[0], SizeOf(Double)), 0);

  CheckEquals(15, ddot(5, @x[0], 0, @y[4], -SizeOf(Double)), 0);
end;

procedure TTestVectorMath.DifferencesReversed_Double;
const x: array[0..8] of Double = (1,2,4,7,11,16,22,29,37);
var y: array[0..6] of Double;
    I: Integer;
begin
  for I := 0 to 6 do
    y[I] := 99;

  Differences(PDouble(@x[8]), PDouble(@y[6]), -2, -2, 9);

  CheckEquals(-15, y[6], 0);
  CheckEquals(-11, y[4], 0);
  CheckEquals(-7, y[2], 0);
  CheckEquals(-3, y[0], 0);
  CheckEquals(99, y[1], 0);
end;

procedure TTestVectorMath.AccumReversed;
const x: array[0..4] of Single = (1,99,2,99,3);
var y: array[0..4] of Single;
begin
  y[1] := 99;

  svAccum(@x[4], -2*SizeOf(Single), @y[4], -2*SizeOf(Single), 3);

  CheckEquals(3, y[4], 0);
  CheckEquals(5, y[2], 0);
  CheckEquals(6, y[0], 0);
  CheckEquals(99, y[1], 0);
end;

procedure TTestVectorMath.ComplexDivideInPlace;
var x, y, expected: array[0..2] of TCmplx128;
    I: Integer;
begin
  for I := 0 to 2 do begin
    x[I] := Cmplx128(I + 1, I + 2);
    y[I] := Cmplx128(I + 3, -I - 1);
    expected[I] := x[I] / y[I];
  end;

  VecDiv(PCmplx128(@x[0]), PCmplx128(@y[0]), PCmplx128(@x[0]), 3);

  for I := 0 to 2 do
    CheckEquals(expected[I], x[I], 1e-12);

  for I := 0 to 2 do
    x[I] := Cmplx128(I + 1, I + 2);

  VecDiv(PCmplx128(@x[0]), PCmplx128(@y[0]), PCmplx128(@y[0]), 3);

  for I := 0 to 2 do
    CheckEquals(expected[I], y[I], 1e-12);
end;

{$endregion}

initialization

  RegisterTest(TTestVectorMath.Suite);

end.
