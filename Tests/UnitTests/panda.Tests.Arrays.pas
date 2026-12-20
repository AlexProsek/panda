unit panda.Tests.Arrays;

interface

{$ifdef FPC}
  {$mode delphiunicode}{$H+}
{$endif}

uses
{$ifndef FPC}
    TestFramework
{$else}
    fpcunit
  , testutils
  , testregistry
{$endif}
  , SysUtils
  , panda.Intfs
  , panda.Arrays
  , panda.Nums
  , panda.Tests.NDATestCase
  ;

type
  TManagedBufferTests = class(TNDATestCase)
  protected
    fDestroyed: Integer;
    procedure CheckLifetime(aAlignment: Integer; aFill: Boolean);
    procedure CheckConstructorFailure(aAlignment: Integer);
  published
    procedure UnalignedLifetime;
    procedure AlignedLifetime;
    procedure FilledUnalignedLifetime;
    procedure FilledAlignedLifetime;
    procedure ViewRetainsValues;
    procedure OverwriteReleasesValue;
    procedure UnalignedConstructorFailure;
    procedure AlignedConstructorFailure;
  end;

  TArrayTests = class(TNDATestCase)
  published
    procedure ArrayConstr1D;
    procedure ArrayConsr2D;

    procedure Reshape2D;

    procedure PermutedArray2D;

    procedure IndexStep1D;
    procedure IndexStep2D;
    procedure IndexStep3D;
    procedure GetItem2D;
    procedure GetItem3D;
    procedure GetItem2Dlvl0;

    procedure GetVecItem;
    procedure GetMatItem;

    procedure SetItem2D;
    procedure SetItem3D;
    procedure SetItem1Dlvl0;
    procedure SetItem2Dlvl0;

    procedure GetVecIdxSet;
    procedure GetMatIdxSetLvl0;
    procedure GetMatIdxSetlvl1;

    procedure GetVecSpanStep;
    procedure GetVecSpanStartOffset;
    procedure GetVecSpanCont;
    procedure GetMatRow;
    procedure GetMatCol;
    procedure GetMatRows;
    procedure GetMatSpanCorners;
    procedure GetMatSpanTopLeftMinor;

    procedure GetMat_SetAndIntIdx;

    procedure GetT3_SetIntSetIdx;
    procedure GetT3_SetSpanSetIdx;
    procedure GetT3_SpanIntSetIdx;

    procedure FillVecByValue;
    procedure FillVecRangeByValue;
    procedure FillMatRowsByValue;
    procedure FillMatColsByValue;
    procedure FillMatCornersByValue;
    procedure PartAssignment;
    procedure FillMatColByVec;
    procedure FillMatColsByVec;

    procedure SetPart2DContLvl0;
    procedure SetPart2DContLvl1;

    procedure SetVecIdxSet;
    procedure SetMatIdxSetLvl0;
    procedure SetMatIdxSetLvl0_SameShapeVal;
    procedure SetMatIdxSetLvl1;

    procedure SetMat_SetAndSpanIdx_ScalarVal;
    procedure SetMat_SetAndIntIdx_VecVal;
    procedure SetMat_SetAndIntIdx_VecVal2;
    procedure SetMat_RevSpanSet;

    procedure SetT3_SetIntIntIdx;
    procedure SetT3_SetIntSetIdx;
    procedure SetT3_SetSpanSetIdx;
    procedure SetT3_SpanSetSetIdx;
    procedure SetT3_SpanSpanSetIdx;
    procedure SetT3_SpanSetSpanIdx;
    procedure SetT3_SpanIntSet_ScalarVal;

    procedure SetT4_SetIntIntIntIdx;
    procedure SetT4_SetIntSetSpanIdx;
    procedure SetT4_SpanSetSpanSetIdx;
    procedure SetT4_SpanSpanSpanSetIdx;
    procedure SetT4_IntSpanSetSpanIdx;

    procedure FillVecIdxSetByValue;

    procedure ReverseVec;
    procedure ReverseMat;

    procedure FlipMatH;
    procedure FlipMatHAssign;

    procedure NestedPart1D;

    procedure GetPackedDataPtr1D;
    procedure GetPackedDataPtr2D;

    procedure CConstFlag1D;
    procedure CConstFlag2D;
    procedure PackReversedAllSizes;
    procedure GetPackedReversed2D;
  end;

  TIndicesTests = class(TNDATestCase)
  published
    procedure NDSpanSizeInc;
    procedure NDSpanSizeDec;
    procedure IntIdxConstr;
    procedure IntIdxCast;

    procedure AllToSpan;

    procedure GetIdxPartShape1D;
    procedure GetSpanPartShape1D;
    procedure GetSetPartShape1D;
    procedure GetIdxPartShape2D;
    procedure GetSpanPartShape2D;
    procedure GetSetAndIdxPartShape2D;
    procedure GetSpanPart;

    procedure IdxSplit;
  end;

  TNDAItTests = class(TNDATestCase)
  published
    procedure PackadArray1D;
    procedure PackedArray2D;
    procedure Array1DWithStrides;
    procedure Array2DWithStrides;
    procedure Array2DLvl0;
    procedure Array2DAPerm;
    procedure Array2DAPermDx;
    procedure Array2DAPermDxDy;

    procedure PackedArray2DStartLvl1;
  end;

  TNDASliceItTests = class(TNDATestCase)
  published
    procedure Array2DRows;
    procedure Array2DCols;
    procedure Array3D_SliceAxes01;
    procedure Array3D_SliceAxes21;
    procedure Array3D_SliceAxes20;
    procedure Array3D_SliceAxes10;
    procedure Array3D_SliceAxis1;
  end;

  TNDASliceItChainTests = class(TNDATestCase)
  published
    procedure SetItArray1D;
    procedure SetItArray2D;

    procedure ItChain3D_IdxSet;
    procedure ItChain3D_SetIdx;
    procedure ItChain3D_SpanSet;
    procedure ItChain3D_SetSpan;
    procedure ItChain3D_IdxSetIdx;

    procedure ItChain2D_SpanSet_Perm;
  end;

  TNDIdxItTests = class(TNDATestCase)
  published
    procedure Array1D;
    procedure Array1DRev;
    procedure Array2D;
    procedure Array2DRevA0;
    procedure Array2DRevA1;
    procedure Array2DAPerm;
  end;

  TNDIdxSetTests = class(TNDATestCase)
  published
    procedure SubMat;
    procedure SubMatRevA0;
    procedure SubMatRevA1;
    procedure SubMatRevA0A1;

    procedure SwapRows;
    procedure SwapCols;
    procedure SwapCorners;

    procedure SwapSlices3DA0;
    procedure SwapSlices3DA1;
    procedure SwapSlices3DA2;

    procedure SwapSlices3DA0A1;
    procedure SwapSlices3DA1A2;

    procedure SwapSlices3DA0A1_ShortExpr;
  end;

  TNDAUtTests = class(TNDATestCase)
  protected const
    dTol = 1e-12;
  published
    procedure FullArray2D;
    procedure MakeArray2D;
    procedure MakeArrayFrom2DDynArray;
    procedure TryAsScalarTest;

    procedure Identity2D_Int;

    procedure GetContDim2DLvl0;
    procedure GetContDim2DLvl1;
    procedure GetContDim2DLvl2;
    procedure GetContDim3DLvl0;
    procedure GetContDim3DLvl1;
    procedure GetContDim3DLvl2;
    procedure GetContDim3DLvl3;

    procedure BroadcastLvlArr2DArr1D;
    procedure BreadcastLvlArr2DArr2D;

    procedure BroadcastableQ2D;
    procedure RBroadcastableQ2D;

    procedure Copy2DPacked;
    procedure Copy2DStridesLvl0;
    procedure Copy2DStridesLvl1;
    procedure Copy2DStrides;

    procedure FillVecByConst;
    procedure FillVecByVec;

    procedure ReinterpretArray_Cmplx1D_Dbl1D;
    procedure ReinterpretArray_Dbl1D_Cmplx1D;
    procedure ReinterpretArray_Cmplx2D_Dbl2D;
    procedure ReinterpretArray_Dbl2D_Cmplx2D;
  end;

  TBinMapTests = class(TNDATestCase)
  published
    procedure TestCompatibleQ;
    procedure TestCompatibleQ_NotComp;
    procedure TestCompatibleQ_4Arr;

    procedure TestContinguousQ_Vec;
    procedure TestContinguousQ_Mat;

    procedure Scalar_Scalar;
    procedure CCArr1D_Scalar;
    procedure Arr1D_Scalar;
    procedure CCLvl1Arr2D_Scalar;
    procedure Arr2D_Scalar;

    procedure CCArr2D_CCArr2D;
    procedure CCArr2D_CCLvl1Arr2D;
    procedure CCArr2D_Arr2D;
    procedure CCLvl1Arr2D_CCLvl1Arr2D;
    procedure Arr2D_Arr2D;
    procedure CCArr2D_CCArr1D;
    procedure Arr1D_ScalarAsArr;

    procedure Scalar_CCArr1D;
    procedure CCArr1D_CCArr2D;
    procedure CCArr1D_CCLvl1Arr2D;
    procedure CCArr1D_Arr2D;
    procedure Arr1D_Arr2D;

    procedure Arr2D_Arr1D;

    procedure Arr1D_Arr2DInv;

    procedure CCArr2D_ColVec;
    procedure ColVec_CCArr2D;
    procedure ColVec_CCArr2D_invalidRMap;

    procedure CCArr3D_ColVec;
    procedure ColVec_CCArr3D;
  end;

  TFncMapTests = class(TNDATestCase)
  published
    procedure Scalar_Arr2D;
    procedure Scalar_CArr2D;
    procedure Arr2D_Scalar;
    procedure Arr2D_Arr2D;
    procedure Arr1D_Arr2D;
    procedure Arr2D_Arr1D;
    procedure Arr2DRev_Arr2D;
  end;

  TNDACvtTests = class(TNDATestCase)
  protected
    procedure CheckImageConversion<T, U>(const aSource: array of T;
      const aExpected: array of U);
  published
    procedure CvtUI8I32;
    procedure CvtUI8I64;
    procedure CvtUI16I32;
    procedure CvtUI16I64;
    procedure CvtI32UI8;
    procedure CvtI32UI16;
    procedure CvtI64UI8;
    procedure CvtI64UI16;
    procedure CvtF64UI8;
    procedure CvtF64UI16;
    procedure CvtI64F32;
    procedure CvtF32F64;
    procedure TryCvtI32I64_NullRes;
    procedure TryCvtI32I64_NotNullRes;
    procedure TryCvtI32I32_NullRes;
    procedure TryCvtI32I32_NotNullRes;
  end;

implementation

uses
    panda.Formatter
  ;

function NDA2Str(const aArr: INDArray): String;
var fmt: TNDAFormatter;
begin
  fmt := TNDAFormatter.Create;
  try
    Result := fmt.GetString(aArr);
  finally
    fmt.Free;
  end;
end;

type
  TBufferTrackedValue = class(TInterfacedObject)
  private
    fDestroyed: PInteger;
  public
    constructor Create(var aDestroyed: Integer);
    destructor Destroy; override;
  end;

  TFailingManagedBuffer = class(TNDABuffer<IInterface>)
  public
    constructor Create(const aValue: IInterface; aAlignment: Integer);
  end;

constructor TBufferTrackedValue.Create(var aDestroyed: Integer);
begin
  inherited Create;
  fDestroyed := @aDestroyed;
end;

destructor TBufferTrackedValue.Destroy;
begin
  Inc(fDestroyed^);
  inherited;
end;

constructor TFailingManagedBuffer.Create(const aValue: IInterface; aAlignment: Integer);
begin
  inherited Create([3], aValue, aAlignment);
  raise EAbort.Create('Test constructor failure after managed values are assigned');
end;

{$region 'TManagedBufferTests'}

procedure TManagedBufferTests.CheckLifetime(aAlignment: Integer; aFill: Boolean);
var M: INDArray<IInterface>;
    V: IInterface;
    I: Integer;
begin
  fDestroyed := 0;
  V := TBufferTrackedValue.Create(fDestroyed);
  if aFill then
    M := TNDABuffer<IInterface>.Create([3], V, aAlignment)
  else begin
    M := TNDABuffer<IInterface>.Create([3], aAlignment);
    for I := 0 to 2 do begin
      CheckTrue(TNDA<IInterface>.PT(M.Data + I * SizeOf(IInterface))^ = nil);
      TNDA<IInterface>.PT(M.Data + I * SizeOf(IInterface))^ := V;
    end;
  end;
  if aAlignment > 0 then
    CheckTrue(NativeUInt(M.Data) mod NativeUInt(aAlignment) = 0);

  V := nil;

  CheckEquals(0, fDestroyed);

  M := nil;

  CheckEquals(1, fDestroyed);
end;

procedure TManagedBufferTests.CheckConstructorFailure(aAlignment: Integer);
var V: IInterface;
begin
  fDestroyed := 0;
  V := TBufferTrackedValue.Create(fDestroyed);

  try
    TFailingManagedBuffer.Create(V, aAlignment);
    Fail('Expected constructor failure');
  except
    on E: EAbort do;
  end;
  V := nil;

  CheckEquals(1, fDestroyed);
end;

procedure TManagedBufferTests.UnalignedLifetime;
begin
  CheckLifetime(0, False);
end;

procedure TManagedBufferTests.AlignedLifetime;
begin
  CheckLifetime(64, False);
end;

procedure TManagedBufferTests.FilledUnalignedLifetime;
begin
  CheckLifetime(0, True);
end;

procedure TManagedBufferTests.FilledAlignedLifetime;
begin
  CheckLifetime(64, True);
end;

procedure TManagedBufferTests.ViewRetainsValues;
var M, V: INDArray<IInterface>;
    Item: IInterface;
begin
  fDestroyed := 0;
  Item := TBufferTrackedValue.Create(fDestroyed);
  M := TNDABuffer<IInterface>.Create([3], Item, 0);
  Item := nil;
  V := M[[NDISpan(0, 1)]];

  M := nil;

  CheckEquals(0, fDestroyed);

  V := nil;

  CheckEquals(1, fDestroyed);
end;

procedure TManagedBufferTests.OverwriteReleasesValue;
var M: INDArray<IInterface>;
begin
  fDestroyed := 0;
  M := TNDABuffer<IInterface>.Create([1], 0);
  TNDA<IInterface>.PT(M.Data)^ := TBufferTrackedValue.Create(fDestroyed);

  TNDA<IInterface>.PT(M.Data)^ := nil;

  CheckEquals(1, fDestroyed);
end;

procedure TManagedBufferTests.UnalignedConstructorFailure;
begin
  CheckConstructorFailure(0);
end;

procedure TManagedBufferTests.AlignedConstructorFailure;
begin
  CheckConstructorFailure(64);
end;

{$endregion}

{$region 'TArrayTests'}

procedure TArrayTests.ArrayConstr1D;
var t: INDArray<Integer>;
begin
  t := TNDAUt.AsArray<Integer>([1, 2, 3]);

  CheckEquals(1, t.NDim);
  CheckEquals(3, t.Shape[0]);
end;

procedure TArrayTests.ArrayConsr2D;
var t: INDArray<Integer>;
begin
  t := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);

  CheckEquals(2, t.NDim);
  CheckEquals(2, t.Shape[0]);
  CheckEquals(3, t.Shape[1]);
end;

procedure TArrayTests.Reshape2D;
var t: TNDAItems<Integer>;
begin
  t := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  t := t.Base.Reshape([3, 2]);

  CheckEquals(2, t.NDim);
  CheckEquals(3, t.Shape[0]);
  CheckEquals(2, t.Shape[1]);

  CheckEquals(1, t[[0, 0]]);
  CheckEquals(2, t[[0, 1]]);

  CheckEquals(3, t[[1, 0]]);
  CheckEquals(4, t[[1, 1]]);

  CheckEquals(5, t[[2, 0]]);
  CheckEquals(6, t[[2, 1]]);
end;

procedure TArrayTests.PermutedArray2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  b := TNDArrayWrapper<Integer>.CreatePermuted(a, [1, 0]);

  CheckEquals(3, b.Shape[0]);
  CheckEquals(2, b.Shape[1]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));

  CheckEquals(1, m[0, 0]);
  CheckEquals(4, m[0, 1]);

  CheckEquals(2, m[1, 0]);
  CheckEquals(5, m[1, 1]);

  CheckEquals(3, m[2, 0]);
  CheckEquals(6, m[2, 1]);
end;

procedure TArrayTests.IndexStep1D;
var t: INDArray<Byte>;
begin
  t := TNDAUt.AsArray<Byte>([1, 2, 3]);

  CheckEquals(1, Length(t.Strides));
  CheckEquals(1, t.Strides[0]);
end;

procedure TArrayTests.IndexStep2D;
var t: INDArray<Byte>;
begin
  t := TNDAUt.AsArray<Byte>([1, 2, 3, 4, 5, 6], [2, 3]);

  CheckEquals(2, Length(t.Strides));
  CheckEquals(3, t.Strides[0]);
  CheckEquals(1, t.Strides[1]);
end;

procedure TArrayTests.IndexStep3D;
var t: INDArray<Byte>;
begin
  t := TNDAUt.AsArray<Byte>(
    [1, 2, 3, 4, 5, 6,
     7, 8, 9, 10, 11, 12],
    [2, 2, 3]
  );

  CheckEquals(3, Length(t.Strides));
  CheckEquals(6, t.Strides[0]);
  CheckEquals(3, t.Strides[1]);
  Checkequals(1, t.Strides[2]);
end;

procedure TArrayTests.GetItem2D;
var t: TNDAItems<Integer>;
begin
  t := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);

  CheckEquals(1, t[[0, 0]]);
  CheckEquals(2, t[[0, 1]]);
  CheckEquals(3, t[[0, 2]]);

  CheckEquals(4, t[[1, 0]]);
  CheckEquals(5, t[[1, 1]]);
  CheckEquals(6, t[[1, 2]]);
end;

procedure TArrayTests.GetItem3D;
var t: TNDAItems<Integer>;
begin
  t := TNDAUt.AsArray<Integer>(
    [1, 2, 3, 4, 5, 6,
     7, 8, 9, 10, 11, 12],
    [2, 2, 3]
  );

  CheckEquals(1, t[[0, 0, 0]]);
  CheckEquals(2, t[[0, 0, 1]]);
  CheckEquals(3, t[[0, 0, 2]]);

  CheckEquals(4, t[[0, 1, 0]]);
  CheckEquals(5, t[[0, 1, 1]]);
  CheckEquals(6, t[[0, 1, 2]]);


  CheckEquals(7,  t[[1, 0, 0]]);
  CheckEquals(8,  t[[1, 0, 1]]);
  CheckEquals(9,  t[[1, 0, 2]]);

  CheckEquals(10, t[[1, 1, 0]]);
  CheckEquals(11, t[[1, 1, 1]]);
  CheckEquals(12, t[[1, 1, 2]]);
end;

procedure TArrayTests.GetItem2Dlvl0;
var a, ar: INDArray<Integer>;
    v: TNDAItems<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  ar := a[[NDI(0)]];

  CheckEquals(1, ar.NDim);
  CheckEquals(3, ar.Shape[0]);

  v := ar;
  CheckEquals(1, v[[0]]);
  CheckEquals(2, v[[1]]);
  CheckEquals(3, v[[2]]);
end;


procedure TArrayTests.GetVecItem;
var a: INDArray<Integer>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5]);
  a := a[[NDI(1)]];

  CheckTrue(TNDAUt.TryAsScalar<Integer>(a, I));
  CheckEquals(2, I);
end;

procedure TArrayTests.GetMatItem;
var a: INDArray<Integer>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5, 6], [2, 3]);
  a := a[[NDI(1), NDI(1)]];

  CheckTrue(TNDAUt.TryAsScalar<Integer>(a, I));
  CheckEquals(5, I);
end;

procedure TArrayTests.SetItem2D;
var t: TNDAItems<Integer>;
begin
  t := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  t[[0, 0]] := 3;
  t[[1, 1]] := 8;

  CheckEquals(3, t[[0, 0]]);
  CheckEquals(2, t[[0, 1]]);
  CheckEquals(3, t[[0, 2]]);

  CheckEquals(4, t[[1, 0]]);
  CheckEquals(8, t[[1, 1]]);
  CheckEquals(6, t[[1, 2]]);
end;

procedure TArrayTests.SetItem3D;
var t: TNDAItems<Integer>;
begin
  t := TNDAUt.AsArray<Integer>(
    [1, 2, 3, 4, 5, 6,
     7, 8, 9, 10, 11, 12],
    [2, 2, 3]
  );
  t[[0, 0, 0]] := 9;
  t[[0, 1, 1]] := 8;
  t[[0, 0, 1]] := 7;

  t[[1, 0, 0]] := 5;
  t[[1, 1, 0]] := 4;
  t[[1, 0, 1]] := 3;

  CheckEquals(9, t[[0, 0, 0]]);
  CheckEquals(7, t[[0, 0, 1]]);
  CheckEquals(3, t[[0, 0, 2]]);

  CheckEquals(4, t[[0, 1, 0]]);
  CheckEquals(8, t[[0, 1, 1]]);
  CheckEquals(6, t[[0, 1, 2]]);


  CheckEquals(5,  t[[1, 0, 0]]);
  CheckEquals(3,  t[[1, 0, 1]]);
  CheckEquals(9,  t[[1, 0, 2]]);

  CheckEquals(4 , t[[1, 1, 0]]);
  CheckEquals(11, t[[1, 1, 1]]);
  CheckEquals(12, t[[1, 1, 2]]);
end;

procedure TArrayTests.SetItem1Dlvl0;
var a, b: INDArray<Integer>;
    v: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2]);
  b := TNDAUt.Scalar<Integer>(4);
  a[[NDI(1)]] := b;

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, v));

  CheckEquals(0, v[0]);
  CheckEquals(4, v[1]);
  CheckEquals(2, v[2]);
end;

procedure TArrayTests.SetItem2Dlvl0;
var a, ar: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5, 6], [2, 3]);
  ar := TNDAUt.AsArray<Integer>([7, 8, 9]);
  a[[NDI(1)]] := ar;

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));

  CheckEquals(1, m[0, 0]);
  CheckEquals(2, m[0, 1]);
  CheckEquals(3, m[0, 2]);

  CheckEquals(7, m[1, 0]);
  CheckEquals(8, m[1, 1]);
  CheckEquals(9, m[1, 2]);
end;

procedure TArrayTests.GetVecIdxSet;
var a, b: INDArray<Integer>;
    barr: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
  b := a[[NDI([0, 2, 2, 0])]];

  CheckTrue(Assigned(b));
  CheckEquals(1, Length(b.Shape));
  CheckEquals(4, b.Shape[0]);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, barr));
  CheckEquals(0, barr[0]);
  CheckEquals(2, barr[1]);
  CheckEquals(2, barr[2]);
  CheckEquals(0, barr[3]);
end;

procedure TArrayTests.GetMatIdxSetLvl0;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := iRng2NDA([3, 3]);
  b := a[[NDI([0, 2, 1])]];

  CheckTrue(Assigned(b));
  CheckEquals(2, Length(b.Shape));
  CheckEquals(3, b.Shape[0]);
  CheckEquals(3, b.Shape[1]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals([1, 2, 3], m[0]);
  CheckEquals([7, 8, 9], m[1]);
  CheckEquals([4, 5, 6], m[2]);
end;

procedure TArrayTests.GetMatIdxSetlvl1;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := iRng2NDA([3, 3]);
  b := a[[NDI([0, 2, 1]), NDI([1, 0, 2])]];

  CheckTrue(Assigned(b));
  CheckEquals(2, Length(b.Shape));
  CheckEquals(3, b.Shape[0]);
  CheckEquals(3, b.Shape[1]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals([2, 1, 3], m[0]);
  CheckEquals([8, 7, 9], m[1]);
  CheckEquals([5, 4, 6], m[2]);

  // This result is the same as Mathematica result, but Python returns
  // array([[2, 7, 6]]) for a[[0, 2, 1], [1, 0, 2]] because Python does
  // index pairing ([0, 2, 1], [1, 0, 2] -> (0, 1), (2, 0), (1, 2)).
  // In Python a[np.ix_([0, 2, 1], [1, 0, 2])] works like Mathematica.
end;

procedure TArrayTests.GetVecSpanStep;
var a, b: INDArray<Integer>;
    barr: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
  b := a[[NDISpan(0, -1, 2)]];

  CheckTrue(Assigned(b));
  CheckEquals(1, Length(b.Shape));
  CheckEquals(5, b.Shape[0]);
  CheckFalse(CContiguousQ(b));

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, barr));
  CheckEquals(0, barr[0]);
  CheckEquals(2, barr[1]);
  CheckEquals(4, barr[2]);
  CheckEquals(6, barr[3]);
  CheckEquals(8, barr[4]);
end;

procedure TArrayTests.GetVecSpanStartOffset;
var a, b: INDArray<Integer>;
    barr: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
  b := a[[NDISpan(2, -1, 2)]];

  CheckTrue(Assigned(b));
  CheckEquals(1, Length(b.Shape));
  CheckEquals(4, b.Shape[0]);
  CheckFalse(CContiguousQ(b));

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, barr));
  CheckEquals(2, barr[0]);
  CheckEquals(4, barr[1]);
  CheckEquals(6, barr[2]);
  CheckEquals(8, barr[3]);
end;

procedure TArrayTests.GetVecSpanCont;
var a, b: INDArray<Integer>;
    barr: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
  b := a[[NDISpan(2, 4)]];

  CheckTrue(Assigned(b));
  CheckEquals(1, Length(b.Shape));
  CheckEquals(3, b.Shape[0]);
  CheckTrue(CContiguousQ(b));

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, barr));
  CheckEquals(2, barr[0]);
  CheckEquals(3, barr[1]);
  CheckEquals(4, barr[2]);
end;

procedure TArrayTests.GetMatRow;
var a, b: INDArray<Integer>;
    barr: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDI(1), NDIAll]];

  CheckTrue(Assigned(b));
  CheckEquals(1, Length(b.Shape));
  CheckEquals(3, b.Shape[0]);
  CheckTrue(CContiguousQ(b));

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, barr));
  CheckEquals(4, barr[0]);
  CheckEquals(5, barr[1]);
  CheckEquals(6, barr[2]);
end;

procedure TArrayTests.GetMatCol;
var a, b: INDArray<Integer>;
    barr: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDIAll, NDI(1)]];

  CheckTrue(Assigned(b));
  CheckEquals(1, Length(b.Shape));
  CheckEquals(3, b.Shape[0]);
  CheckFalse(CContiguousQ(b));

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, barr));
  CheckEquals(2, barr[0]);
  CheckEquals(5, barr[1]);
  CheckEquals(8, barr[2]);
end;

procedure TArrayTests.GetMatRows;
var a, b: INDArray<Integer>;
    bm: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDISpan(0, 1), NDIAll]];

  CheckTrue(Assigned(b));
  CheckEquals(2, Length(b.Shape));
  CheckEquals(2, b.Shape[0]);
  CheckEquals(3, b.Shape[1]);
  CheckTrue(CContiguousQ(b));

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, bm));
  CheckEquals(1, bm[0, 0]);
  CheckEquals(2, bm[0, 1]);
  CheckEquals(3, bm[0, 2]);
  CheckEquals(4, bm[1, 0]);
  CheckEquals(5, bm[1, 1]);
  CheckEquals(6, bm[1, 2]);
end;

procedure TArrayTests.GetMatSpanCorners;
var a, b: INDArray<Integer>;
    bm: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDISpan(0, -1, 2), NDISpan(0, -1, 2)]];

  CheckTrue(Assigned(b));
  CheckEquals(2, Length(b.Shape));
  CheckEquals(2, b.Shape[0]);
  CheckEquals(2, b.Shape[1]);
  CheckFalse(CContiguousQ(b));

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, bm));
  CheckEquals(1, bm[0, 0]);
  CheckEquals(3, bm[0, 1]);
  CheckEquals(7, bm[1, 0]);
  CheckEquals(9, bm[1, 1]);
end;

procedure TArrayTests.GetMatSpanTopLeftMinor;
var a, b: INDArray<Integer>;
    bm: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDISpan(0, 1), NDISpan(0, 1)]];

  CheckTrue(Assigned(b));
  CheckEquals(2, Length(b.Shape));
  CheckEquals(2, b.Shape[0]);
  CheckEquals(2, b.Shape[1]);
  CheckFalse(CContiguousQ(b));

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, bm));
  CheckEquals(1, bm[0, 0]);
  CheckEquals(2, bm[0, 1]);
  CheckEquals(4, bm[1, 0]);
  CheckEquals(5, bm[1, 1]);
end;

procedure TArrayTests.GetMat_SetAndIntIdx;
var a, b: INDArray<Integer>;
    v: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([1], [1, 1]);
  b := a[[NDISet([0]), NDI(0)]];

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, v));
  CheckEquals([1], v);

  a := TNDAUt.AsArray<Integer>([1, 2], [2, 1]);
  b := a[[NDISet([1, 0]), NDI(0)]];

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, v));
  CheckEquals([2, 1], v);

  a := TNDAUt.AsArray<Integer>([[1, 2], [3, 4]]);
  b := a[[NDISet([1, 0]), NDI(1)]];

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, v));
  CheckEquals([4, 2], v);
end;

procedure TArrayTests.GetT3_SetIntSetIdx;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[[1, 2, 3], [4, 5, 6]], [[7, 8, 9], [10, 11, 12]]]);
  b := a[[NDISet([1, 0]), NDI(0), NDISet([2, 0])]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(2, Length(m));
  CheckEquals([9, 7], m[0]);
  CheckEquals([3, 1], m[1]);
end;

procedure TArrayTests.GetT3_SetSpanSetIdx;
var a, b: INDArray<Integer>;
    t: TArray<TArray<TArray<Integer>>>;
begin
  a := TNDAUt.AsArray<Integer>([
    [[ 1,  2,  3,  4], [ 5,  6,  7,  8], [ 9, 10, 11, 12]],
    [[13, 14, 15, 16], [17, 18, 19, 20], [21, 22, 23, 24]]
  ]);
  b := a[[NDISet([1, 0]), NDIAll(2), NDISet([2, 0])]];

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(b, t));
  CheckEquals(2, Length(t));

  CheckEquals([15, 13], t[0, 0]);
  CheckEquals([23, 21], t[0, 1]);
  CheckEquals([ 3,  1], t[1, 0]);
  CheckEquals([11,  9], t[1, 1]);
end;

procedure TArrayTests.GetT3_SpanIntSetIdx;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([1, 2], [2, 1, 1]);
  b := a[[NDISpan(0, 1), NDI(0), NDISet([0])]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(2, Length(m));
  CheckEquals([1], m[0]);
  CheckEquals([2], m[1]);
end;


procedure TArrayTests.FillVecByValue;
var a: INDArray<Integer>;
    arr: TArray<Integer>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5]);
  a[[NDIAll]] := TNDAUt.Scalar<Integer>(10);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, arr));
  CheckEquals(5, Length(arr));
  for I := 0 to High(arr) do
    CheckEquals(10, arr[I]);
end;

procedure TArrayTests.FillVecRangeByValue;
var a: INDArray<Integer>;
    arr: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5]);
  a[[NDISpan(1, 3)]] := TNDAUt.Scalar<Integer>(0);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, arr));
  CheckEquals(5, Length(arr));
  CheckEquals(1, arr[0]);
  CheckEquals(0, arr[1]);
  CheckEquals(0, arr[2]);
  CheckEquals(0, arr[3]);
  CheckEquals(5, arr[4]);
end;

procedure TArrayTests.FillMatRowsByValue;
var a: INDArray<Integer>;
    am: TArray<TArray<Integer>>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a[[NDISpan(1), NDIAll]] := TNDAUt.Scalar<Integer>(0);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, am));
  for I := 0 to 2 do
    CheckEquals(I + 1, am[0, I]);
  for I := 0 to 2 do begin
    CheckEquals(0, am[1, I]);
    CheckEquals(0, am[2, I]);
  end;
end;

procedure TArrayTests.FillMatColsByValue;
var a: INDArray<Integer>;
    am: TArray<TArray<Integer>>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a[[NDIAll, NDISpan(1)]] := TNDAUt.Scalar<Integer>(0);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, am));
  for I := 0 to 2 do
    CheckEquals(3*I + 1, am[I, 0]);
  for I := 0 to 2 do begin
    CheckEquals(0, am[I, 1]);
    CheckEquals(0, am[I, 2]);
  end;
end;

procedure TArrayTests.FillMatCornersByValue;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.Full<Integer>([3, 3], 0);
  a[[NDISpan(0, -1, 2), NDISpan(0, -1, 2)]] := TNDAUt.Scalar<Integer>(3);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));

  CheckEquals(3, m[0, 0]);
  CheckEquals(0, m[0, 1]);
  CheckEquals(3, m[0, 2]);

  CheckEquals(0, m[1, 0]);
  CheckEquals(0, m[1, 1]);
  CheckEquals(0, m[1, 2]);

  CheckEquals(3, m[2, 0]);
  CheckEquals(0, m[2, 1]);
  CheckEquals(3, m[2, 2]);
end;

procedure TArrayTests.PartAssignment;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  b := TNDAUt.AsArray<Integer>([[7, 8], [9, 10], [11, 12]]);

  a[[NDIAll, NDI(1)]] := b[[NDI(1), NDIAll]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));

  CheckEquals(2, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));

  CheckEquals(1,  m[0, 0]);
  CheckEquals(9,  m[0, 1]);
  CheckEquals(3,  m[0, 2]);

  CheckEquals(4,  m[1, 0]);
  CheckEquals(10, m[1, 1]);
  CheckEquals(6,  m[1, 2]);
end;

procedure TArrayTests.FillMatColByVec;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := TNDAUt.AsArray<Integer>([3, 2, 1]);

  a[[NDIAll, NDI(0)]] := b;

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));

  CheckEquals(3, Length(m));
  CheckEquals([3, 2, 3], m[0]);
  CheckEquals([2, 5, 6], m[1]);
  CheckEquals([1, 8, 9], m[2]);
end;

procedure TArrayTests.FillMatColsByVec;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := TNDAUt.AsArray<Integer>([[3], [2], [1]]);

  a[[NDIAll, NDISpan(0,1)]] := b;

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));

  CheckEquals(3, Length(m));
  CheckEquals([3, 3, 3], m[0]);
  CheckEquals([2, 2, 6], m[1]);
  CheckEquals([1, 1, 9], m[2]);
end;

procedure TArrayTests.SetPart2DContLvl0;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  b := TNDAUt.AsArray<Integer>([[1, 1, 1], [2, 2, 2]]);
  a[[NDIAll, NDIAll]] := b[[NDIAll, NDIAll]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));

  CheckEquals(2, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));

  CheckEquals(1,  m[0, 0]);
  CheckEquals(1,  m[0, 1]);
  CheckEquals(1,  m[0, 2]);

  CheckEquals(2,  m[1, 0]);
  CheckEquals(2,  m[1, 1]);
  CheckEquals(2,  m[1, 2]);
end;

procedure TArrayTests.SetPart2DContLvl1;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := TNDAUt.AsArray<Integer>([[1, 1, 1], [2, 2, 2]]);
  a[[NDIAll(2), NDIAll]] := b[[NDIAll, NDIAll]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));

  CheckEquals(3, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));
  CheckEquals(3, Length(m[2]));

  CheckEquals(1,  m[0, 0]);
  CheckEquals(1,  m[0, 1]);
  CheckEquals(1,  m[0, 2]);

  CheckEquals(4,  m[1, 0]);
  CheckEquals(5,  m[1, 1]);
  CheckEquals(6,  m[1, 2]);

  CheckEquals(2,  m[2, 0]);
  CheckEquals(2,  m[2, 1]);
  CheckEquals(2,  m[2, 2]);
end;

procedure TArrayTests.SetVecIdxSet;
var a: INDArray<Integer>;
    arr: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2, 3, 4]);
  a[[NDI([1, 0, 2])]] := TNDAUt.AsArray<Integer>([3, 4, 5]);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, arr));
  CheckEquals(5, Length(arr));
  CheckEquals(4, arr[0]);
  CheckEquals(3, arr[1]);
  CheckEquals(5, arr[2]);
  CheckEquals(3, arr[3]);
  CheckEquals(4, arr[4]);
end;

procedure TArrayTests.SetMatIdxSetLvl0;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a[[NDI([0, 2])]] := TNDAUt.AsArray<Integer>([6, 5, 4]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  CheckEquals([6, 5, 4], m[0]);
  CheckEquals([4, 5, 6], m[1]);
  CheckEquals([6, 5, 4], m[2]);
end;

procedure TArrayTests.SetMatIdxSetLvl0_SameShapeVal;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a[[NDI([0, 2])]] := TNDAUt.AsArray<Integer>([[3, 2, 1], [9, 8, 7]]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  CheckEquals([3, 2, 1], m[0]);
  CheckEquals([4, 5, 6], m[1]);
  CheckEquals([9, 8, 7], m[2]);
end;

procedure TArrayTests.SetMatIdxSetLvl1;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a[[NDIAll, NDI([0, 2])]] := TNDAUt.AsArray<Integer>([6, 5, 4]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  CheckEquals([6, 2, 6], m[0]);
  CheckEquals([5, 5, 5], m[1]);
  CheckEquals([4, 8, 4], m[2]);
end;

procedure TArrayTests.SetMat_SetAndSpanIdx_ScalarVal;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([1], [1, 1]);
  a[[NDISet([0]), NDISpan(0,0)]] := TNDAUt.Scalar<Integer>(2);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(1, Length(m));
  CheckEquals([2], m[0]);
end;

procedure TArrayTests.SetMat_SetAndIntIdx_VecVal;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([1], [1, 1]);
  a[[NDISet([0]), NDI(0)]] := TNDAUt.AsArray<Integer>([2]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(1, Length(m));
  CheckEquals([2], m[0]);

  a := TNDAUt.AsArray<Integer>([1], [1, 1]);
  a[[NDI(0), NDISet([0])]] := TNDAUt.AsArray<Integer>([3]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(1, Length(m));
  CheckEquals([3], m[0]);
end;

procedure TArrayTests.SetMat_SetAndIntIdx_VecVal2;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1], [2]]);
  a[[NDISet([1, 0]), NDI(0)]] := TNDAUt.AsArray<Integer>([3, 4]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals([4], m[0]);
  CheckEquals([3], m[1]);

  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  a[[NDISet([1, 0]), NDI(1)]] := TNDAUt.AsArray<Integer>([7, 8]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals([1, 8, 3], m[0]);
  CheckEquals([4, 7, 6], m[1]);
end;

procedure TArrayTests.SetMat_RevSpanSet;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a[[NDISpan(-1, 0, -2), NDISet([2, 0])]] := TNDAUt.AsArray<Integer>([[8, 7], [6, 5]]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  CheckEquals([5, 2, 6], m[0]);
  CheckEquals([4, 5, 6], m[1]);
  CheckEquals([7, 8, 8], m[2]);

  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a[[NDISpan(-1, 0, -2), NDISet([2, 0])]] := TNDAUt.Scalar<Integer>(10);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  CheckEquals([10, 2, 10], m[0]);
  CheckEquals([ 4, 5,  6], m[1]);
  CheckEquals([10, 8, 10], m[2]);
end;

procedure TArrayTests.SetT3_SetIntIntIdx;
var a: INDArray<Integer>;
    t: TArray<TArray<TArray<Integer>>>;
begin
  a := TNDAUt.AsArray<Integer>([[[1, 2, 3], [4, 5, 6]], [[7, 8, 9], [10, 11, 12]]]);
  a[[NDISet([1, 0]), NDI(0), NDI(1)]] := TNDAUt.AsArray<Integer>([20, 21]);

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, t));
  CheckEquals(2, Length(t));
  CheckEquals([ 1, 21,  3], t[0, 0]);
  CheckEquals([ 4,  5,  6], t[0, 1]);
  CheckEquals([ 7, 20,  9], t[1, 0]);
  CheckEquals([10, 11, 12], t[1, 1]);
end;

procedure TArrayTests.SetT3_SetIntSetIdx;
var a: INDArray<Integer>;
    t: TArray<TArray<TArray<Integer>>>;
begin
  a := TNDAUt.AsArray<Integer>([[[1, 2, 3], [4, 5, 6]], [[7, 8, 9], [10, 11, 12]]]);
  a[[NDISet([1, 0]), NDI(0), NDISet([2, 0])]] := TNDAUt.AsArray<Integer>([[20, 21], [22, 23]]);

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, t));
  CheckEquals(2, Length(t));
  CheckEquals([23,  2, 22], t[0, 0]);
  CheckEquals([ 4,  5,  6], t[0, 1]);
  CheckEquals([21,  8, 20], t[1, 0]);
  CheckEquals([10, 11, 12], t[1, 1]);

  a := TNDAUt.AsArray<Integer>([[[1, 2, 3], [4, 5, 6]], [[7, 8, 9], [10, 11, 12]]]);
  a[[NDISet([1, 0]), NDI(1), NDISet([2, 0])]] := TNDAUt.AsArray<Integer>([[20, 21], [22, 23]]);

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, t));
  CheckEquals(2, Length(t));
  CheckEquals([ 1,  2,  3], t[0, 0]);
  CheckEquals([23,  5, 22], t[0, 1]);
  CheckEquals([ 7,  8,  9], t[1, 0]);
  CheckEquals([21, 11, 20], t[1, 1]);
end;

procedure TArrayTests.SetT3_SetSpanSetIdx;
var a, b: INDArray<Integer>;
    t: TArray<TArray<TArray<Integer>>>;
begin
  a := TNDAUt.AsArray<Integer>([
    [[ 1,  2,  3,  4], [ 5,  6,  7,  8], [ 9, 10, 11, 12]],
    [[13, 14, 15, 16], [17, 18, 19, 20], [21, 22, 23, 24]]
  ]);
  b := TNDAUt.AsArray<Integer>([
    [[30, 31], [32, 33]],
    [[34, 35], [36, 37]]
  ]);
  a[[NDISet([1, 0]), NDIAll(2), NDISet([2, 0])]] := b;

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, t));
  CheckEquals(2, Length(t));

  CheckEquals([35,  2, 34,  4], t[0, 0]);
  CheckEquals([ 5,  6,  7,  8], t[0, 1]);
  CheckEquals([37, 10, 36, 12], t[0, 2]);

  CheckEquals([31, 14, 30, 16], t[1, 0]);
  CheckEquals([17, 18, 19, 20], t[1, 1]);
  CheckEquals([33, 22, 32, 24], t[1, 2]);
end;

procedure TArrayTests.SetT3_SpanSetSetIdx;
var a, b: INDArray<Integer>;
    t: TArray<TArray<TArray<Integer>>>;
begin
  a := TNDAUt.AsArray<Integer>([
    [[ 1,  2,  3,  4], [ 5,  6,  7,  8], [ 9, 10, 11, 12]],
    [[13, 14, 15, 16], [17, 18, 19, 20], [21, 22, 23, 24]],
    [[25, 26, 27, 28], [29, 30, 31, 32], [33, 34, 35, 36]]
  ]);
  b := TNDAUt.AsArray<Integer>([
    [[40, 41], [42, 43]],
    [[44, 45], [46, 47]]
  ]);
  a[[NDIAll(2), NDISet([2, 0]), NDISet([2, 1])]] := b;

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, t));
  CheckEquals(3, Length(t));

  CheckEquals([ 1, 43, 42,  4], t[0, 0]);
  CheckEquals([ 5,  6,  7,  8], t[0, 1]);
  CheckEquals([ 9, 41, 40, 12], t[0, 2]);

  CheckEquals([13, 14, 15, 16], t[1, 0]);
  CheckEquals([17, 18, 19, 20], t[1, 1]);
  CheckEquals([21, 22, 23, 24], t[1, 2]);

  CheckEquals([25, 47, 46, 28], t[2, 0]);
  CheckEquals([29, 30, 31, 32], t[2, 1]);
  CheckEquals([33, 45, 44, 36], t[2, 2]);
end;

procedure TArrayTests.SetT3_SpanSpanSetIdx;
var a, b: INDArray<Integer>;
    t: TArray<TArray<TArray<Integer>>>;
begin
  a := TNDAUt.AsArray<Integer>([
    [[ 1,  2,  3,  4], [ 5,  6,  7,  8], [ 9, 10, 11, 12]],
    [[13, 14, 15, 16], [17, 18, 19, 20], [21, 22, 23, 24]],
    [[25, 26, 27, 28], [29, 30, 31, 32], [33, 34, 35, 36]]
  ]);
  b := TNDAUt.AsArray<Integer>([
    [[40, 41], [42, 43]],
    [[44, 45], [46, 47]]
  ]);
  a[[NDIAll(2), NDIAll(2), NDISet([2, 1])]] := b;

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, t));
  CheckEquals(3, Length(t));

  CheckEquals([ 1, 41, 40,  4], t[0, 0]);
  CheckEquals([ 5,  6,  7,  8], t[0, 1]);
  CheckEquals([ 9, 43, 42, 12], t[0, 2]);

  CheckEquals([13, 14, 15, 16], t[1, 0]);
  CheckEquals([17, 18, 19, 20], t[1, 1]);
  CheckEquals([21, 22, 23, 24], t[1, 2]);

  CheckEquals([25, 45, 44, 28], t[2, 0]);
  CheckEquals([29, 30, 31, 32], t[2, 1]);
  CheckEquals([33, 47, 46, 36], t[2, 2]);
end;

procedure TArrayTests.SetT3_SpanSetSpanIdx;
var a, b: INDArray<Integer>;
    t: TArray<TArray<TArray<Integer>>>;
begin
  a := TNDAUt.AsArray<Integer>([
    [[ 1,  2,  3,  4], [ 5,  6,  7,  8], [ 9, 10, 11, 12]],
    [[13, 14, 15, 16], [17, 18, 19, 20], [21, 22, 23, 24]],
    [[25, 26, 27, 28], [29, 30, 31, 32], [33, 34, 35, 36]]
  ]);
  b := TNDAUt.AsArray<Integer>([
    [[40, 41], [42, 43]],
    [[44, 45], [46, 47]]
  ]);
  a[[NDIAll(2), NDISet([2, 0]), NDIAll(2)]] := b;

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, t));
  CheckEquals(3, Length(t));

  CheckEquals([42,  2, 43,  4], t[0, 0]);
  CheckEquals([ 5,  6,  7,  8], t[0, 1]);
  CheckEquals([40, 10, 41, 12], t[0, 2]);

  CheckEquals([13, 14, 15, 16], t[1, 0]);
  CheckEquals([17, 18, 19, 20], t[1, 1]);
  CheckEquals([21, 22, 23, 24], t[1, 2]);

  CheckEquals([46, 26, 47, 28], t[2, 0]);
  CheckEquals([29, 30, 31, 32], t[2, 1]);
  CheckEquals([44, 34, 45, 36], t[2, 2]);
end;

procedure TArrayTests.SetT3_SpanIntSet_ScalarVal;
var a: INDArray<Integer>;
    t: TArray<TArray<TArray<Integer>>>;
begin
  a := TNDAUt.AsArray<Integer>([1], [1,1,1]);
  a[[NDISpan(0,0), NDI(0), NDISet([0])]] := TNDAUt.Scalar<Integer>(10);

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, t));
  CheckEquals(1, Length(t));
  CheckEquals([10], t[0, 0]);

  a := TNDAUt.AsArray<Integer>([1, 2], [2, 1, 1]);
  a[[NDISpan(0, 1), NDI(0), NDISet([0])]] := TNDAUt.Scalar<Integer>(10);

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, t));
  CheckEquals(2, Length(t));
  CheckEquals([10], t[0, 0]);
  CheckEquals([10], t[1, 0]);
end;

procedure TArrayTests.SetT4_SetIntIntIntIdx;
var a, b, expected: INDArray<Integer>;
    I, J, K, L, P: Integer;
begin
  a := iRng2NDA([2, 2, 3, 4]);
  b := iRng2NDA([2], 100);
  expected := iRng2NDA([2, 2, 3, 4]);
  for P := 0 to 1 do
    expected.SetItem([1 - P, 1, 1, 2], b.GetItem([P]));

  a[[NDISet([1, 0]), NDI(1), NDI(1), NDI(2)]] := b;

  for I := 0 to 1 do
    for J := 0 to 1 do
      for K := 0 to 2 do
        for L := 0 to 3 do
          CheckEquals(expected.GetItem([I, J, K, L]), a.GetItem([I, J, K, L]),
            Format('Item [%d, %d, %d, %d]', [I, J, K, L]));
end;

procedure TArrayTests.SetT4_SetIntSetSpanIdx;
var a, b, expected: INDArray<Integer>;
    I, J, K, L, P, Q, R: Integer;
begin
  a := iRng2NDA([2, 2, 3, 4]);
  b := iRng2NDA([2, 2, 2], 100);
  expected := iRng2NDA([2, 2, 3, 4]);
  for P := 0 to 1 do
    for Q := 0 to 1 do
      for R := 0 to 1 do
        expected.SetItem([1 - P, 1, 2 - 2 * Q, 2 * R], b.GetItem([P, Q, R]));

  a[[NDISet([1, 0]), NDI(1), NDISet([2, 0]), NDIAll(2)]] := b;

  for I := 0 to 1 do
    for J := 0 to 1 do
      for K := 0 to 2 do
        for L := 0 to 3 do
          CheckEquals(expected.GetItem([I, J, K, L]), a.GetItem([I, J, K, L]),
            Format('Item [%d, %d, %d, %d]', [I, J, K, L]));
end;

procedure TArrayTests.SetT4_SpanSetSpanSetIdx;
var a, b, expected: INDArray<Integer>;
    I, J, K, L, P, Q, R, S: Integer;
begin
  a := iRng2NDA([3, 3, 5, 4]);
  b := iRng2NDA([2, 2, 3, 2], 100);
  expected := iRng2NDA([3, 3, 5, 4]);
  for P := 0 to 1 do
    for Q := 0 to 1 do
      for R := 0 to 2 do
        for S := 0 to 1 do
          expected.SetItem([2 * P, 2 - 2 * Q, 2 * R, 3 - 2 * S],
            b.GetItem([P, Q, R, S]));

  a[[NDIAll(2), NDISet([2, 0]), NDIAll(2), NDISet([3, 1])]] := b;

  for I := 0 to 2 do
    for J := 0 to 2 do
      for K := 0 to 4 do
        for L := 0 to 3 do
          CheckEquals(expected.GetItem([I, J, K, L]), a.GetItem([I, J, K, L]),
            Format('Item [%d, %d, %d, %d]', [I, J, K, L]));
end;

procedure TArrayTests.SetT4_SpanSpanSpanSetIdx;
var a, b, expected: INDArray<Integer>;
    I, J, K, L, P, Q, R, S: Integer;
begin
  a := iRng2NDA([3, 3, 3, 4]);
  b := iRng2NDA([2, 2, 2, 2], 100);
  expected := iRng2NDA([3, 3, 3, 4]);
  for P := 0 to 1 do
    for Q := 0 to 1 do
      for R := 0 to 1 do
        for S := 0 to 1 do
          expected.SetItem([2 * P, 2 * Q, 2 * R, 3 - 2 * S],
            b.GetItem([P, Q, R, S]));

  a[[NDIAll(2), NDIAll(2), NDIAll(2), NDISet([3, 1])]] := b;

  for I := 0 to 2 do
    for J := 0 to 2 do
      for K := 0 to 2 do
        for L := 0 to 3 do
          CheckEquals(expected.GetItem([I, J, K, L]), a.GetItem([I, J, K, L]),
            Format('Item [%d, %d, %d, %d]', [I, J, K, L]));
end;

procedure TArrayTests.SetT4_IntSpanSetSpanIdx;
var a, b, expected: INDArray<Integer>;
    I, J, K, L, P, Q, R: Integer;
    s: String;
begin
  a := iRng2NDA([2, 3, 3, 4]);
  b := iRng2NDA([2, 2, 2], 100);
  expected := iRng2NDA([2, 3, 3, 4]);
  for P := 0 to 1 do
    for Q := 0 to 1 do
      for R := 0 to 1 do
        expected.SetItem([1, 2 * P, 2 - 2 * Q, 2 * R], b.GetItem([P, Q, R]));

  a[[NDI(1), NDIAll(2), NDISet([2, 0]), NDIAll(2)]] := b;

  s := NDA2Str(a);

  for I := 0 to 1 do
    for J := 0 to 2 do
      for K := 0 to 2 do
        for L := 0 to 3 do
          CheckEquals(expected.GetItem([I, J, K, L]), a.GetItem([I, J, K, L]),
            Format('Item [%d, %d, %d, %d]', [I, J, K, L]));
end;

procedure TArrayTests.FillVecIdxSetByValue;
var a: INDArray<Integer>;
    arr: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2]);
  a[[NDI([0, 2])]] := TNDAUt.Scalar<Integer>(8);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, arr));
  CheckEquals(3, Length(arr));
  CheckEquals(8, arr[0]);
  CheckEquals(1, arr[1]);
  CheckEquals(8, arr[2]);
end;

procedure TArrayTests.ReverseVec;
var a, b: INDArray<Integer>;
    v: TArray<Integer>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5, 6]);
  b := a[[NDIAll(-1)]];

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, v));
  CheckEquals(6, Length(v));
  for I := 0 to High(v) do
    CheckEquals(6 - I, v[I]);
end;

procedure TArrayTests.ReverseMat;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I, J: Integer;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDIAll(-1), NDIAll(-1)]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(3, Length(m));
  for I := 0 to High(m) do begin
    CheckEquals(3, Length(m[I]));
    for J := 0 to High(m[I]) do
      CheckEquals(9 - 3 * I - J, m[I, J]);
  end;
end;

procedure TArrayTests.FlipMatH;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I, J: Integer;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDIAll(-1), NDIAll]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(3, Length(m));
  for I := 0 to High(m) do begin
    CheckEquals(3, Length(m[I]));
    for J := 0 to High(m[I]) do
      CheckEquals(7 - 3 * I + J, m[I, J]);
  end;
end;

procedure TArrayTests.FlipMatHAssign;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I, J: Integer;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := TNDAUt.Copy<Integer>(a);
  b[[NDIAll, NDIAll]] := a[[NDIAll(-1), NDIAll]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(3, Length(m));
  for I := 0 to High(m) do begin
    CheckEquals(3, Length(m[I]));
    for J := 0 to High(m[I]) do
      CheckEquals(7 - 3 * I + J, m[I, J]);
  end;
end;

procedure TArrayTests.NestedPart1D;
var a, b: INDArray<Integer>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5]);
  b := a[[NDISpan(2)]][[NDIFirst]];

  CheckTrue(TNDAUt.TryAsScalar<Integer>(b, I));
  CheckEquals(3, I);
end;

procedure TArrayTests.GetPackedDataPtr1D;
var a: INDArray<Byte>;
    buff: TBytes;
    pBuff: PByte;
begin
  a := TNDAUt.AsArray<Byte>([1, 2, 3]);
  pBuff := GetPackedDataPtr(a, buff);
  CheckEquals(Pointer(a.Data), Pointer(pBuff));

  pBuff := GetPackedDataPtr(a[[NDIAll(2)]], buff);
  CheckEquals(2, Length(buff));
  CheckEquals(1, buff[0]);
  CheckEquals(3, buff[1]);
  CheckEquals(Pointer(buff), Pointer(pBuff));
end;

procedure TArrayTests.GetPackedDataPtr2D;
var a: INDArray<Byte>;
    buff: TBytes;
    pBuff: PByte;
begin
  a := TNDAUt.AsArray<Byte>([[1, 2, 3], [4, 5, 6]]);
  pBuff := GetPackedDataPtr(a, buff);
  CheckEquals(Pointer(a.Data), Pointer(pBuff));

  pBuff := GetPackedDataPtr(a[[NDIAll, NDIAll(2)]], buff);
  CheckEquals(4, Length(buff));
  CheckEquals(1, buff[0]);
  CheckEquals(3, buff[1]);
  CheckEquals(4, buff[2]);
  CheckEquals(6, buff[3]);
  CheckEquals(Pointer(buff), Pointer(pBuff));
end;

procedure TArrayTests.CConstFlag1D;
var a, b: INDArray<Byte>;
begin
  a := TNDAUt.AsArray<Byte>([[1, 2, 3], [4, 5, 6]]);

  b := a[[NDI(0)]];
  CheckTrue((b.Flags and NDAF_C_CONTIGUOUS) <> 0);

  b := a[[NDIAll, NDI(0)]];
  CheckTrue((b.Flags and NDAF_C_CONTIGUOUS) = 0);
end;

procedure TArrayTests.CConstFlag2D;
var a, b: INDArray<Integer>;
begin
  a := iRng2NDA([3, 2, 3]);

  b := a[[NDI(0)]];
  CheckTrue((b.Flags and NDAF_C_CONTIGUOUS) <> 0);
  b := a[[NDI(1)]];
  CheckTrue((b.Flags and NDAF_C_CONTIGUOUS) <> 0);

  b := a[[NDI(1), NDI(0)]];
  CheckTrue((b.Flags and NDAF_C_CONTIGUOUS) <> 0);

  b := a[[NDIAll, NDI(0)]];
  CheckTrue((b.Flags and NDAF_C_CONTIGUOUS) = 0);

  b := a[[NDIAll, NDIAll, NDI(0)]];
  CheckTrue((b.Flags and NDAF_C_CONTIGUOUS) = 0);
end;

procedure TArrayTests.PackReversedAllSizes;
const Sizes: array[0..5] of Integer = (1,2,4,8,16,3);
var src, dst: TBytes;
    itemSize, I, J: Integer;
begin
  for itemSize in Sizes do begin
    SetLength(src, 5*itemSize);
    SetLength(dst, 3*itemSize);
    for I := 0 to 4 do
      for J := 0 to itemSize - 1 do
        src[I*itemSize + J] := I + 1;

    PackBytes(@src[4*itemSize], PByte(dst), 3, -2*itemSize, itemSize);

    for I := 0 to 2 do
      for J := 0 to itemSize - 1 do
        CheckEquals(5 - 2*I, dst[I*itemSize + J]);
  end;
end;

procedure TArrayTests.GetPackedReversed2D;
var A: INDArray<Integer>;
    buffer: TBytes;
    data: PInteger;
    I: Integer;
begin
  A := TNDAUt.AsArray<Integer>([1,2,3,4,5,6], [2,3]);
  A := A[[NDISpan(1,0,-1), NDISpan(2,0,-1)]];

  data := PInteger(GetPackedDataPtr(A, buffer));

  for I := 0 to 5 do
    CheckEquals(6 - I, PInteger(PByte(data) + I*SizeOf(Integer))^);
end;

{$endregion}

{$region 'TIndicesTests'}

procedure TIndicesTests.NDSpanSizeInc;
begin
  CheckEquals(10, NDISpanSize(10, NDISpan()));
  CheckEquals(0,  NDISpanSize(10, NDISpan(0, -1, -1)));
  CheckEquals(5,  NDISpanSize(10, NDISpan(0, -1, 2)));
  CheckEquals(4,  NDISpanSize(10, NDISpan(0, -1, 3)));
end;

procedure TIndicesTests.NDSpanSizeDec;
begin
  CheckEquals(10, NDISpanSize(10, NDISpan(-1, 0, -1)));
  CheckEquals(0,  NDISpanSize(10, NDISpan(-1, 0, 1)));
  CheckEquals(5,  NDISpanSize(10, NDISpan(-1, 0, -2)));
  CheckEquals(4,  NDISpanSize(10, NDISpan(-1, 0, -3)));
end;

procedure TIndicesTests.IntIdxConstr;
var idx: INDIntIndex;
begin
  idx := TNDIntIdx.Create(10);
  CheckTrue(nditInt = idx.IndexType);
  CheckEquals(10, idx.Value);
end;

procedure TIndicesTests.IntIdxCast;
var idx: INDIndex;
    iidx: INDIntIndex;
begin
  idx := TNDIntIdx.Create(10);
  CheckTrue(nditInt = idx.IndexType);
  iidx := (idx as INDIntIndex);
  CheckEquals(10, iidx.Value);
end;

procedure TIndicesTests.AllToSpan;
var a: INDArray<Integer>;
    va: TNDAVecItems<Integer>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2, 3, 4]);
  va := a[[NDIAllTo(2)]];

  CheckEquals(3, va.Length);
  for I := 0 to va.Length - 1 do
    CheckEquals(I, va[I]);

  va := a[[NDIAllTo(2, -1)]];

  CheckEquals(3, va.Length);
  for I := 0 to va.Length - 1 do
    CheckEquals(4 - I, va[I]);
end;

procedure TIndicesTests.GetIdxPartShape1D;
var a: INDArray<Integer>;
    s: TNDAShape;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2, 3, 4]);

  s := GetPartShape(a, [NDI(1)]);
  CheckEquals(0, Length(s));
end;

procedure TIndicesTests.GetSpanPartShape1D;
var a: INDArray<Integer>;
    s: TNDAShape;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2, 3, 4]);

  s := GetPartShape(a, [NDIAll(2)]);
  CheckEquals(1, Length(s));
  CheckEquals(3, s[0]);
end;

procedure TIndicesTests.GetSetPartShape1D;
var a: INDArray<Integer>;
    s: TNDAShape;
begin
  a := TNDAUt.AsArray<Integer>([0, 1, 2, 3, 4]);

  s := GetPartShape(a, [NDI([1, 0, 0, 2])]);
  CheckEquals(1, Length(s));
  CheckEquals(4, s[0]);
end;

procedure TIndicesTests.GetIdxPartShape2D;
var a: INDArray<Integer>;
    s: TNDAShape;
begin
  a := iRng2NDA([2, 3]);

  s := GetPartShape(a, [NDI(1), NDI(1)]);
  CheckEquals(0, Length(s));
end;

procedure TIndicesTests.GetSpanPartShape2D;
var a: INDArray<Integer>;
    s: TNDAShape;
begin
  a := iRng2NDA([3, 3]);

  s := GetPartShape(a, [NDIAll(2), NDIAll(2)]);
  CheckEquals(2, Length(s));
  CheckEquals(2, s[0]);
  CheckEquals(2, s[1]);
end;

procedure TIndicesTests.GetSetAndIdxPartShape2D;
var a: INDArray<Integer>;
    s: TNDAShape;
begin
  a := iRng2NDA([3, 3]);

  s := GetPartShape(a, [NDISet([0]), NDI(0)]);
  CheckEquals([1], s);
end;

procedure TIndicesTests.GetSpanPart;
var a: INDArray<Integer>;
    s: TNDAShape;
begin
  a := iRng2NDA([2, 3, 2]);

  s := GetPartShape(a, [NDI([0, 0, 1]), NDIAll(2), NDI(1)]);
  CheckEquals(2, Length(s));
  CheckEquals(3, s[0]);
  CheckEquals(2, s[1]);
end;

procedure TIndicesTests.IdxSplit;
var setIdx, spanIdx: INDIndexSeq;
    axes: TArray<Integer>;
begin
  NDISplit([NDI(1), NDISet([2, 0]), NDI(0)], setIdx, spanIdx, axes);

  CheckEquals(1, Length(setIdx));
  CheckTrue(setIdx[0].IndexType = nditSet);

  CheckEquals(2, Length(spanIdx));
  CheckTrue(spanIdx[0].IndexType = nditInt);
  CheckTrue(spanIdx[1].IndexType = nditInt);

  CheckEquals(3, Length(axes));
  CheckEquals(1, axes[0]);
  CheckEquals(0, axes[1]);
  CheckEquals(2, axes[2]);
end;

{$endregion}

{$region 'TNDAItTests'}

procedure TNDAItTests.PackadArray1D;
var a: INDArray<Integer>;
    it: TNDAIt;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5]);

  it := TNDAIt.Create(a);
  try
    I := 1;
    while it.MoveNext do begin
      CheckEquals(I, PInteger(it.Current)^);
      Inc(I);
    end;
    CheckEquals(6, I);
  finally
    it.Free;
  end;
end;

procedure TNDAItTests.PackedArray2D;
var a: INDArray<Integer>;
    it: TNDAIt;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);

  it := TNDAIt.Create(a);
  try
    I := 1;
    while it.MoveNext do begin
      CheckEquals(I, PInteger(it.Current)^);
      Inc(I);
    end;
    CheckEquals(7, I);
  finally
    it.Free;
  end;
end;

procedure TNDAItTests.Array1DWithStrides;
var a: INDArray<Integer>;
    it: TNDAIt;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5]);
  a := a[[NDISpan(0, -1, 2)]];

  it := TNDAIt.Create(a);
  try
    I := 1;
    while it.MoveNext do begin
      CheckEquals(I, PInteger(it.Current)^);
      Inc(I, 2);
    end;
    CheckEquals(7, I);
  finally
    it.Free;
  end;
end;

procedure TNDAItTests.Array2DWithStrides;
var a: INDArray<Integer>;
    it: TNDAIt;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a := a[[NDISpan(0, -1, 2), NDISpan(0, -1, 2)]];

  it := TNDAIt.Create(a);
  try
    CheckTrue(it.MoveNext);
    CheckEquals(1, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(3, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(7, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(9, PInteger(it.Current)^);
    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDAItTests.Array2DLvl0;
var a: INDArray<Integer>;
    it: TNDAIt;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a := a[[NDISpan(0, -1, 2), NDISpan(0, -1, 2)]];

  it := TNDAIt.Create(a, 0);
  try
    CheckTrue(it.MoveNext);
    CheckEquals(1, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(7, PInteger(it.Current)^);
    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDAItTests.Array2DAPerm;
var a: INDArray<Integer>;
    it: TNDAIt;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);

  it := TNDAIt.Create(a, TArray<Integer>.Create(1, 0));
  try
    CheckTrue(it.MoveNext);
    CheckEquals(1, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(4, PInteger(it.Current)^);

    CheckTrue(it.MoveNext);
    CheckEquals(2, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(5, PInteger(it.Current)^);

    CheckTrue(it.MoveNext);
    CheckEquals(3, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(6, PInteger(it.Current)^);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDAItTests.Array2DAPermDx;
var a: INDArray<Integer>;
    it: TNDAIt;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  a := a[[NDIAll, NDIAll(2)]];

  it := TNDAIt.Create(a, TArray<Integer>.Create(1, 0));
  try
    CheckTrue(it.MoveNext);
    CheckEquals(1, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(4, PInteger(it.Current)^);

    CheckTrue(it.MoveNext);
    CheckEquals(3, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(6, PInteger(it.Current)^);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDAItTests.Array2DAPermDxDy;
var a: INDArray<Integer>;
    it: TNDAIt;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a := a[[NDIAll(2), NDIAll(2)]];

  it := TNDAIt.Create(a, TArray<Integer>.Create(1, 0));
  try
    CheckTrue(it.MoveNext);
    CheckEquals(1, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(7, PInteger(it.Current)^);

    CheckTrue(it.MoveNext);
    CheckEquals(3, PInteger(it.Current)^);
    CheckTrue(it.MoveNext);
    CheckEquals(9, PInteger(it.Current)^);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDAItTests.PackedArray2DStartLvl1;
var a: INDArray<Integer>;
    it: TNDAIt;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);

  it := TNDAIt.Create(a, 1, -1);
  try
    I := 1;
    while it.MoveNext do begin
      CheckEquals(I, PInteger(it.Current)^);
      Inc(I);
    end;
    CheckEquals(4, I);
  finally
    it.Free;
  end;
end;

{$endregion}

{$region 'TNDASliceItTests'}

procedure TNDASliceItTests.Array2DRows;
var a: INDArray<Integer>;
    v: TArray<Integer>;
    it: TNDASliceIt;
begin
  a := iRng2NDA([2, 3]);
  it := TNDASliceIt.Create(a, 0);
  try
    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals(3, Length(v));
    CheckEquals(1, v[0]);
    CheckEquals(2, v[1]);
    CheckEquals(3, v[2]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals(3, Length(v));
    CheckEquals(4, v[0]);
    CheckEquals(5, v[1]);
    CheckEquals(6, v[2]);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItTests.Array2DCols;
var a: INDArray<Integer>;
    v: TArray<Integer>;
    it: TNDASliceIt;
begin
  a := iRng2NDA([2, 3]);
  it := TNDASliceIt.Create(a, 1, -1);
  try
    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals(2, Length(v));
    CheckEquals(1, v[0]);
    CheckEquals(4, v[1]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals(2, Length(v));
    CheckEquals(2, v[0]);
    CheckEquals(5, v[1]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals(2, Length(v));
    CheckEquals(3, v[0]);
    CheckEquals(6, v[1]);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItTests.Array3D_SliceAxes01;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    it: TNDASliceIt;
begin
  a := iRng2NDA([2, 3, 2]);
  it := TNDASliceIt.Create(a, 2, -1);
  try
    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([1, 3, 5],  m[0]);
    CheckEquals([7, 9, 11], m[1]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([2, 4, 6],   m[0]);
    CheckEquals([8, 10, 12], m[1]);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItTests.Array3D_SliceAxes21;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    it: TNDASliceIt;
begin
  a := iRng2NDA([2, 3, 2]);
  it := TNDASliceIt.Create(a, 0, 0, [0, 2, 1]);
  try
    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([1, 3, 5], m[0]);
    CheckEquals([2, 4, 6], m[1]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([7, 9,  11], m[0]);
    CheckEquals([8, 10, 12], m[1]);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItTests.Array3D_SliceAxes20;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    it: TNDASliceIt;
begin
  a := iRng2NDA([2, 3, 2]);
  it := TNDASliceIt.Create(a, 0, 0, [1, 2, 0]);
  try
    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([1, 7], m[0]);
    CheckEquals([2, 8], m[1]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([3, 9],  m[0]);
    CheckEquals([4, 10], m[1]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([5, 11], m[0]);
    CheckEquals([6, 12], m[1]);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItTests.Array3D_SliceAxes10;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    it: TNDASliceIt;
begin
  a := iRng2NDA([2, 3, 2]);
  it := TNDASliceIt.Create(a, 0, 0, [2, 1, 0]);
  try
    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([1, 7],  m[0]);
    CheckEquals([3, 9],  m[1]);
    CheckEquals([5, 11], m[2]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([2, 8],  m[0]);
    CheckEquals([4, 10], m[1]);
    Checkequals([6, 12], m[2]);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItTests.Array3D_SliceAxis1;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    it: TNDASliceIt;
begin
  a := iRng2NDA([2, 3, 2]);
  it := TNDASliceIt.Create(a, 1, 1);
  try
    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([1, 2],  m[0]);
    CheckEquals([7, 8],  m[1]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([3, 4],  m[0]);
    CheckEquals([9, 10], m[1]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(it.CurrentSlice, m));
    CheckEquals([5, 6],   m[0]);
    CheckEquals([11, 12], m[1]);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

{$endregion}

{$region 'TNDASliceSetItTests'}

procedure TNDASliceItChainTests.SetItArray1D;
var a: INDArray<Integer>;
    it: TNDASliceSetIt;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5]);
  it := TNDASliceSetIt.Create(a, [1, 3]);
  try
    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsScalar<Integer>(it.CurrentSlice, I));
    CheckEquals(2, I);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsScalar<Integer>(it.CurrentSlice, I));
    CheckEquals(4, I);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItChainTests.SetItArray2D;
var a: INDArray<Integer>;
    it: TNDASliceSetIt;
    v: TArray<Integer>;
begin
  a := iRng2NDA([3, 2]);
  it := TNDASliceSetIt.Create(a, [0, 2, 0]);
  try
    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals(2, Length(v));
    CheckEquals(1, v[0]);
    CheckEquals(2, v[1]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals(2, Length(v));
    CheckEquals(5, v[0]);
    CheckEquals(6, v[1]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals(2, Length(v));
    CheckEquals(1, v[0]);
    CheckEquals(2, v[1]);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItChainTests.ItChain3D_IdxSet;
var a: INDArray<Integer>;
    it: TNDASliceItChain;
    v: TArray<Integer>;
    s: TNDAShape;
begin
  a := iRng2NDA([3, 2, 3]);

  it := TNDASliceItChain.Create(a, [NDI(0), NDI([0, 1, 1])]);
  try
    s := it.CurrentSlice.Shape;
    CheckEquals(1, Length(s));
    CheckEquals(3, s[0]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([1, 2, 3], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([4, 5, 6], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([4, 5, 6], v);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItChainTests.ItChain3D_SetIdx;
var a: INDArray<Integer>;
    it: TNDASliceItChain;
    v: TArray<Integer>;
    s: TNDAShape;
begin
  a := iRng2NDA([3, 2, 3]);

  it := TNDASliceItChain.Create(a, [NDI([0, 1, 1]), NDI(0)]);
  try
    s := it.CurrentSlice.Shape;
    CheckEquals(1, Length(s));
    CheckEquals(3, s[0]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([1, 2, 3], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([7, 8, 9], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([7, 8, 9], v);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItChainTests.ItChain3D_SpanSet;
var a: INDArray<Integer>;
    it: TNDASliceItChain;
    v: TArray<Integer>;
    s: TNDAShape;
begin
  a := iRng2NDA([3, 2, 3]);

  it := TNDASliceItChain.Create(a, [NDIAll(2), NDI([0, 1, 1])]);
  try
    s := it.CurrentSlice.Shape;
    CheckEquals(1, Length(s));
    CheckEquals(3, s[0]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([1, 2, 3], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([4, 5, 6], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([4, 5, 6], v);


    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([13, 14, 15], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([16, 17, 18], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([16, 17, 18], v);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItChainTests.ItChain3D_SetSpan;
var a: INDArray<Integer>;
    it: TNDASliceItChain;
    v: TArray<Integer>;
    s: TNDAShape;
begin
  a := iRng2NDA([3, 2, 3]);

  it := TNDASliceItChain.Create(a, [NDI([0, 1, 1]), NDIAll(2)]);
  try
    s := it.CurrentSlice.Shape;
    CheckEquals(1, Length(s));
    CheckEquals(3, s[0]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([1, 2, 3], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([7, 8, 9], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([7, 8, 9], v);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItChainTests.ItChain3D_IdxSetIdx;
var a: INDArray<Integer>;
    it: TNDASliceItChain;
    v: Integer;
    s: TNDAShape;
begin
  a := iRng2NDA([3, 2, 3]);

  it := TNDASliceItChain.Create(a, [NDI(0), NDI([1, 0]), NDI(1)]);
  try
    s := it.CurrentSlice.Shape;
    CheckEquals(0, Length(s));

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsScalar<Integer>(it.CurrentSlice, v));
    CheckEquals(5, v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsScalar<Integer>(it.CurrentSlice, v));
    CheckEquals(2, v);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDASliceItChainTests.ItChain2D_SpanSet_Perm;
var a, b: INDArray<Integer>;
    it: TNDASliceItChain;
    v: TArray<Integer>;
    s: TNDAShape;
begin
  a := iRng2NDA([3, 3]);
  // original problem:
  // a = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
  // a[::2, [0, 1]] -> [[1, 2], [4, 5], [7, 8]]

  b := TNDArrayWrapper<Integer>.CreatePermuted(a, [1, 0]);

  it := TNDASliceItChain.Create(b, [NDI([0, 1])]);
  try
    s := it.CurrentSlice.Shape;
    CheckEquals(1, Length(s));
    CheckEquals(3, s[0]);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([1, 4, 7], v);

    CheckTrue(it.MoveNext);
    CheckTrue(TNDAUt.TryAsDynArray<Integer>(it.CurrentSlice, v));
    CheckEquals([2, 5, 8], v);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

{$endregion}

{$region 'TNDIdxItTests'}

procedure TNDIdxItTests.Array1D;
var shape, idx: TArray<NativeInt>;
    revAxis: TArray<Boolean>;
    it: TNDIdxIt;
    I: Integer;
begin
  shape := TArray<NativeInt>.Create(4);
  revAxis := TArray<Boolean>.Create(False);

  it := TNDIdxIt.Create(shape, revAxis);
  try
    idx := it.CurrentIndex;
    CheckEquals(1, Length(idx));
    I := 0;
    while it.MoveNext do begin
      CheckEquals(I, idx[0]);
      Inc(I);
    end;
    CheckEquals(4, I);
  finally
    it.Free;
  end;
end;

procedure TNDIdxItTests.Array1DRev;
var shape, idx: TArray<NativeInt>;
    revAxis: TArray<Boolean>;
    it: TNDIdxIt;
    I: Integer;
begin
  shape := TArray<NativeInt>.Create(4);
  revAxis := TArray<Boolean>.Create(True);

  it := TNDIdxIt.Create(shape, revAxis);
  try
    idx := it.CurrentIndex;
    CheckEquals(1, Length(idx));
    I := 3;
    while it.MoveNext do begin
      CheckEquals(I, idx[0]);
      Dec(I);
    end;
    CheckEquals(-1, I);
  finally
    it.Free;
  end;
end;

procedure TNDIdxItTests.Array2D;
var shape, idx: TArray<NativeInt>;
    revAxis: TArray<Boolean>;
    it: TNDIdxIt;
begin
  shape := TArray<NativeInt>.Create(2, 3);
  revAxis := TArray<Boolean>.Create(False, False);

  it := TNDIdxIt.Create(shape, revAxis);
  try
    idx := it.CurrentIndex;
    CheckEquals(2, Length(idx));

    CheckTrue(it.MoveNext);
    CheckEquals([0, 0], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([0, 1], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([0, 2], idx);

    CheckTrue(it.MoveNext);
    CheckEquals([1, 0], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([1, 1], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([1, 2], idx);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDIdxItTests.Array2DRevA0;
var shape, idx: TArray<NativeInt>;
    revAxis: TArray<Boolean>;
    it: TNDIdxIt;
begin
  shape := TArray<NativeInt>.Create(2, 3);
  revAxis := TArray<Boolean>.Create(True, False);

  it := TNDIdxIt.Create(shape, revAxis);
  try
    idx := it.CurrentIndex;
    CheckEquals(2, Length(idx));

    CheckTrue(it.MoveNext);
    CheckEquals([1, 0], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([1, 1], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([1, 2], idx);

    CheckTrue(it.MoveNext);
    CheckEquals([0, 0], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([0, 1], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([0, 2], idx);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDIdxItTests.Array2DRevA1;
var shape, idx: TArray<NativeInt>;
    revAxis: TArray<Boolean>;
    it: TNDIdxIt;
begin
  shape := TArray<NativeInt>.Create(2, 3);
  revAxis := TArray<Boolean>.Create(False, True);

  it := TNDIdxIt.Create(shape, revAxis);
  try
    idx := it.CurrentIndex;
    CheckEquals(2, Length(idx));

    CheckTrue(it.MoveNext);
    CheckEquals([0, 2], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([0, 1], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([0, 0], idx);

    CheckTrue(it.MoveNext);
    CheckEquals([1, 2], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([1, 1], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([1, 0], idx);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

procedure TNDIdxItTests.Array2DAPerm;
var shape, idx: TArray<NativeInt>;
    revAxis: TArray<Boolean>;
    perm: TArray<Integer>;
    it: TNDIdxIt;
begin
  shape := TArray<NativeInt>.Create(2, 3);
  revAxis := TArray<Boolean>.Create(False, False);
  perm := TArray<Integer>.Create(1, 0);

  it := TNDIdxIt.Create(shape, revAxis, perm);
  try
    idx := it.CurrentIndex;
    CheckEquals(2, Length(idx));

    CheckTrue(it.MoveNext);
    CheckEquals([0, 0], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([1, 0], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([2, 0], idx);

    CheckTrue(it.MoveNext);
    CheckEquals([0, 1], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([1, 1], idx);
    CheckTrue(it.MoveNext);
    CheckEquals([2, 1], idx);

    CheckFalse(it.MoveNext);
  finally
    it.Free;
  end;
end;

{$endregion}

{$region 'TNDIdxSetTests'}

procedure TNDIdxSetTests.SubMat;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDI([0, 2]), NDI([0, 2])]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(2, Length(m));
  CheckEquals([1, 3], m[0]);
  CheckEquals([7, 9], m[1]);
end;

procedure TNDIdxSetTests.SubMatRevA0;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDI([2, 0]), NDI([0, 2])]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(2, Length(m));
  CheckEquals([7, 9], m[0]);
  CheckEquals([1, 3], m[1]);
end;

procedure TNDIdxSetTests.SubMatRevA1;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDI([0, 2]), NDI([2, 0])]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(2, Length(m));
  CheckEquals([3, 1], m[0]);
  CheckEquals([9, 7], m[1]);
end;

procedure TNDIdxSetTests.SubMatRevA0A1;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := a[[NDI([2, 0]), NDI([2, 0])]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(2, Length(m));
  CheckEquals([9, 7], m[0]);
  CheckEquals([3, 1], m[1]);
end;

procedure TNDIdxSetTests.SwapRows;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a[[NDI([0, 2]), NDIAll]] := a[[NDI([2, 0]), NDIAll]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  CheckEquals([7, 8, 9], m[0]);
  CheckEquals([4, 5, 6], m[1]);
  CheckEquals([1, 2, 3], m[2]);
end;

procedure TNDIdxSetTests.SwapCols;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a[[NDIAll, NDI([0, 2])]] := a[[NDIAll, NDI([2, 0])]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  CheckEquals([3, 2, 1], m[0]);
  CheckEquals([6, 5, 4], m[1]);
  CheckEquals([9, 8, 7], m[2]);
end;

procedure TNDIdxSetTests.SwapCorners;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a[[NDI([2, 0]), NDI([0, 2])]] := a[[NDI([0, 2]), NDI([2, 0])]];

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  CheckEquals([9, 2, 7], m[0]);
  CheckEquals([4, 5, 6], m[1]);
  CheckEquals([3, 8, 1], m[2]);
end;

procedure TNDIdxSetTests.SwapSlices3DA0;
var a: INDArray<Integer>;
    m: TArray<TArray<TArray<Integer>>>;
begin
  a := iRng2NDA([3, 3, 2]);
  a[[NDI([0, 2]), NDIAll, NDIAll]] := a[[NDI([2, 0]), NDIAll, NDIAll]];

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, m));
  CheckEquals(3, Length(m));

  CheckEquals(3, Length(m[0]));
  CheckEquals([13, 14], m[0, 0]);
  CheckEquals([15, 16], m[0, 1]);
  CheckEquals([17, 18], m[0, 2]);

  CheckEquals(3, Length(m[1]));
  CheckEquals([ 7,  8], m[1, 0]);
  CheckEquals([ 9, 10], m[1, 1]);
  CheckEquals([11, 12], m[1, 2]);

  CheckEquals(3, Length(m[2]));
  CheckEquals([1, 2], m[2, 0]);
  CheckEquals([3, 4], m[2, 1]);
  CheckEquals([5, 6], m[2, 2]);
end;

procedure TNDIdxSetTests.SwapSlices3DA1;
var a: INDArray<Integer>;
    m: TArray<TArray<TArray<Integer>>>;
begin
  a := iRng2NDA([3, 3, 2]);
  a[[NDIAll, NDI([0, 2]), NDIAll]] := a[[NDIAll, NDI([2, 0]), NDIAll]];

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, m));
  CheckEquals(3, Length(m));

  CheckEquals(3, Length(m[0]));
  CheckEquals([5, 6], m[0, 0]);
  CheckEquals([3, 4], m[0, 1]);
  CheckEquals([1, 2], m[0, 2]);

  CheckEquals(3, Length(m[1]));
  CheckEquals([11, 12], m[1, 0]);
  CheckEquals([ 9, 10], m[1, 1]);
  CheckEquals([ 7,  8], m[1, 2]);

  CheckEquals(3, Length(m[2]));
  CheckEquals([17, 18], m[2, 0]);
  CheckEquals([15, 16], m[2, 1]);
  CheckEquals([13, 14], m[2, 2]);
end;

procedure TNDIdxSetTests.SwapSlices3DA2;
var a: INDArray<Integer>;
    m: TArray<TArray<TArray<Integer>>>;
begin
  a := iRng2NDA([3, 3, 2]);
  a[[NDIAll, NDIAll, NDI([0, 1])]] := a[[NDIAll, NDIAll, NDI([1, 0])]];

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, m));
  CheckEquals(3, Length(m));

  CheckEquals(3, Length(m[0]));
  CheckEquals([2, 1], m[0, 0]);
  CheckEquals([4, 3], m[0, 1]);
  CheckEquals([6, 5], m[0, 2]);

  CheckEquals(3, Length(m[1]));
  CheckEquals([ 8,  7], m[1, 0]);
  CheckEquals([10,  9], m[1, 1]);
  CheckEquals([12, 11], m[1, 2]);

  CheckEquals(3, Length(m[2]));
  CheckEquals([14, 13], m[2, 0]);
  CheckEquals([16, 15], m[2, 1]);
  CheckEquals([18, 17], m[2, 2]);
end;

procedure TNDIdxSetTests.SwapSlices3DA0A1;
var a: INDArray<Integer>;
    m: TArray<TArray<TArray<Integer>>>;
begin
  a := iRng2NDA([3, 3, 2]);
  a[[NDI([0, 2]), NDI([2, 0]), NDIAll]] := a[[NDI([2, 0]), NDI([0, 2]), NDIAll]];

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, m));
  CheckEquals(3, Length(m));

  CheckEquals(3, Length(m[0]));
  CheckEquals([17, 18], m[0, 0]);
  CheckEquals([ 3,  4], m[0, 1]);
  CheckEquals([13, 14], m[0, 2]);

  CheckEquals(3, Length(m[1]));
  CheckEquals([ 7,  8], m[1, 0]);
  CheckEquals([ 9, 10], m[1, 1]);
  CheckEquals([11, 12], m[1, 2]);

  CheckEquals(3, Length(m[2]));
  CheckEquals([ 5,  6], m[2, 0]);
  CheckEquals([15, 16], m[2, 1]);
  CheckEquals([ 1,  2], m[2, 2]);
end;

procedure TNDIdxSetTests.SwapSlices3DA1A2;
var a: INDArray<Integer>;
    m: TArray<TArray<TArray<Integer>>>;
begin
  a := iRng2NDA([3, 3, 2]);
  a[[NDIAll, NDI([2, 0]), NDI([1, 0])]] := a[[NDIAll, NDI([0, 2]), NDI([0, 1])]];

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, m));
  CheckEquals(3, Length(m));

  CheckEquals(3, Length(m[0]));
  CheckEquals([ 6,  5], m[0, 0]);
  CheckEquals([ 3,  4], m[0, 1]);
  CheckEquals([ 2,  1], m[0, 2]);

  CheckEquals(3, Length(m[1]));
  CheckEquals([12, 11], m[1, 0]);
  CheckEquals([ 9, 10], m[1, 1]);
  CheckEquals([ 8,  7], m[1, 2]);

  CheckEquals(3, Length(m[2]));
  CheckEquals([18, 17], m[2, 0]);
  CheckEquals([15, 16], m[2, 1]);
  CheckEquals([14, 13], m[2, 2]);
end;

procedure TNDIdxSetTests.SwapSlices3DA0A1_ShortExpr;
var a: INDArray<Integer>;
    m: TArray<TArray<TArray<Integer>>>;
begin
  a := iRng2NDA([3, 3, 2]);
  a[[NDI([0, 2]), NDI([2, 0])]] := a[[NDI([2, 0]), NDI([0, 2])]];

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, m));
  CheckEquals(3, Length(m));

  CheckEquals(3, Length(m[0]));
  CheckEquals([17, 18], m[0, 0]);
  CheckEquals([ 3,  4], m[0, 1]);
  CheckEquals([13, 14], m[0, 2]);

  CheckEquals(3, Length(m[1]));
  CheckEquals([ 7,  8], m[1, 0]);
  CheckEquals([ 9, 10], m[1, 1]);
  CheckEquals([11, 12], m[1, 2]);

  CheckEquals(3, Length(m[2]));
  CheckEquals([ 5,  6], m[2, 0]);
  CheckEquals([15, 16], m[2, 1]);
  CheckEquals([ 1,  2], m[2, 2]);
end;

{$endregion}

{$region 'TNDAUtTests'}

procedure TNDAUtTests.FullArray2D;
var a: INDArray;
    m: TArray<TArray<Integer>>;
    I, J: Integer;
begin
  a := TNDAUt.Full<Integer>([2, 3], 2);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  for I := 0 to High(m) do begin
    CheckEquals(3, Length(m[I]));
    for J := 0 to High(m[I]) do
      CheckEquals(2, m[I, J]);
  end;
end;

procedure TNDAUtTests.MakeArray2D;
var a: INDArray;
    m: TArray<TArray<Integer>>;
    I, J: Integer;
const data: array [0..5] of Integer = (1, 2, 3, 4, 5, 6);
begin
  a := TNDAUt.AsArray<Integer>(data, [2, 3]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));
  for I := 0 to High(m) do
    for J := 0 to High(m[I]) do
      CheckEquals(3*I + J + 1, m[I, J]);
end;

procedure TNDAUtTests.MakeArrayFrom2DDynArray;
var a: TNDAItems<Integer>;
    I, J: Integer;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);

  CheckEquals(2, a.NDim);
  CheckEquals(2, a.Shape[0]);
  CheckEquals(3, a.Shape[1]);

  for I := 0 to 1 do
    for J := 0 to 2 do
      CheckEquals(I * 3 + J + 1, a[[I, J]]);
end;

procedure TNDAUtTests.TryAsScalarTest;
var s: INDArray;
    val: Integer;
begin
  s := TNDScalar<Integer>.Create(10);
  CheckTrue(TNDAUt.TryAsScalar<Integer>(s, val));
  CheckEquals(10, val);
end;

procedure TNDAUtTests.Identity2D_Int;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.Identity<Integer>(3);
  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals([1, 0, 0], m[0]);
  CheckEquals([0, 1, 0], m[1]);
  CheckEquals([0, 0, 1], m[2]);
end;

procedure TNDAUtTests.GetContDim2DLvl0;
var a: INDArray<Byte>;
    sz: NativeInt;
    lvl: Integer;
begin
  a := TNDAUt.AsArray<Byte>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  lvl := GetCContLvl(a, sz);
  CheckEquals(0, lvl);
  CheckEquals(9, sz);
end;

procedure TNDAUtTests.GetContDim2DLvl1;
var a: INDArray<Byte>;
    sz: NativeInt;
    lvl: Integer;
begin
  a := TNDAUt.AsArray<Byte>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a := a[[NDIAll, NDISpan(1)]];
  lvl := GetCContLvl(a, sz);
  CheckEquals(1, lvl);
  CheckEquals(2, sz);
end;

procedure TNDAUtTests.GetContDim2DLvl2;
var a: INDArray<Byte>;
    sz: NativeInt;
    lvl: Integer;
begin
  a := TNDAUt.AsArray<Byte>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a := a[[NDIAll, NDISpan(0, -1, 2)]];
  lvl := GetCContLvl(a, sz);
  CheckEquals(2, lvl);
  CheckEquals(1, sz);
end;

procedure TNDAUtTests.GetContDim3DLvl0;
var a: INDArray<Byte>;
    sz: NativeInt;
    lvl: Integer;
begin
  a := TNDAUt.AsArray<Byte>(
    [1,   2,  3,  4,  5,  6,
     7,   8,  9, 10, 11, 12,
     13, 14, 15, 16, 17, 18],
    [3, 2, 3]
  );
  lvl := GetCContLvl(a, sz);
  CheckEquals(0, lvl);
  CheckEquals(18, sz);

  a := a[[NDISpan(1,2), NDIAll, NDIAll]];
  lvl := GetCContLvl(a, sz);
  CheckEquals(0, lvl);
  CheckEquals(12, sz);
end;

procedure TNDAUtTests.GetContDim3DLvl1;
var a: INDArray<Byte>;
    sz: NativeInt;
    lvl: Integer;
begin
  a := TNDAUt.AsArray<Byte>(
    [1,   2,  3,  4,  5,  6,
     7,   8,  9, 10, 11, 12,
     13, 14, 15, 16, 17, 18],
    [3, 2, 3]
  );
  a := a[[NDIAll, NDISpan(1), NDIAll]];
  lvl := GetCContLvl(a, sz);
  CheckEquals(1, lvl);
  CheckEquals(3, sz);
end;

procedure TNDAUtTests.GEtContDim3DLvl2;
var a: INDArray<Byte>;
    sz: NativeInt;
    lvl: Integer;
begin
  a := TNDAUt.AsArray<Byte>(
    [1, 2, 3, 4, 5, 6,
     7, 8, 9, 10, 11, 12],
    [2, 2, 3]
  );
  a := a[[NDIAll, NDIAll, NDISpan(1)]];
  lvl := GetCContLvl(a, sz);
  CheckEquals(2, lvl);
  CheckEquals(2, sz);
end;

procedure TNDAUtTests.GetContDim3DLvl3;
var a: INDArray<Byte>;
    sz: NativeInt;
    lvl: Integer;
begin
  a := TNDAUt.AsArray<Byte>(
    [1, 2, 3, 4, 5, 6,
     7, 8, 9, 10, 11, 12],
    [2, 2, 3]
  );
  a := a[[NDIAll, NDIAll, NDISpan(0, -1, 2)]];
  lvl := GetCContLvl(a, sz);
  CheckEquals(3, lvl);
  CheckEquals(1, sz);
end;

procedure TNDAUtTests.BroadcastLvlArr2DArr1D;
var a, b: INDArray<Integer>;
    lvl: Integer;
begin
  a := TNDAUt.Full<Integer>([2, 3], 0);
  b := TNDAUt.Full<Integer>([3], 0);
  lvl := BroadcastLvl(a, b);

  CheckEquals(1, lvl);
end;

procedure TNDAUtTests.BreadcastLvlArr2DArr2D;
var a, b: INDArray<Integer>;
    lvl: Integer;
begin
  a := TNDAUt.Full<Integer>([2, 3], 0);
  b := TNDAUt.Full<Integer>([2, 3], 0);
  lvl := BroadcastLvl(a, b);

  CheckEquals(0, lvl);
end;

procedure TNDAUtTests.BroadcastableQ2D;
var a, b: INDArray<Integer>;
    axis: Integer;
begin
  a := TNDAUt.Full<Integer>([3, 2], 0);
  b := TNDAUt.Full<Integer>([1, 2], 0);

  CheckTrue(BroadcastableQ(a, b, axis));
  CheckEquals(0, axis);
  CheckTrue(BroadcastableQ(b, a, axis));
  CheckEquals(0, axis);

  a := TNDAUt.Full<Integer>([3, 2], 0);
  b := TNDAUt.Full<Integer>([3, 1], 0);

  CheckTrue(BroadcastableQ(a, b, axis));
  CheckEquals(1, axis);
  CheckTrue(BroadcastableQ(b, a, axis));
  CheckEquals(1, axis);

  a := TNDAUt.Full<Integer>([3, 2], 0);
  b := TNDAUt.Full<Integer>([3, 2], 0);

  CheckTrue(BroadcastableQ(a, b, axis));
  CheckEquals(-1, axis);

  a := TNDAUt.Full<Integer>([3, 2], 0);
  b := TNDAUt.Full<Integer>([3, 3], 0);

  CheckFalse(BroadcastableQ(a, b, axis));
  CheckFalse(BroadcastableQ(b, a, axis));
end;

procedure TNDAUtTests.RBroadcastableQ2D;
var a, b: INDArray<Integer>;
    axis: Integer;
begin
  a := TNDAUt.Full<Integer>([3, 2], 0);
  b := TNDAUt.Full<Integer>([1, 2], 0);

  CheckTrue(RBroadcastableQ(a, b, axis));
  CheckEquals(0, axis);
  CheckFalse(RBroadcastableQ(b, a, axis));
  CheckEquals(-1, axis);

  a := TNDAUt.Full<Integer>([3, 2], 0);
  b := TNDAUt.Full<Integer>([3, 1], 0);

  CheckTrue(RBroadcastableQ(a, b, axis));
  CheckEquals(1, axis);
  CheckFalse(RBroadcastableQ(b, a, axis));
  CheckEquals(-1, axis);
end;

procedure TNDAUtTests.Copy2DPacked;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I, J: Integer;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  a := TNDAUt.Copy<Integer>(a);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));
  for I := 0 to High(m) do
    for J := 0 to High(m[I]) do
      CheckEquals(3*I + J + 1, m[I, J]);
end;

procedure TNDAUtTests.Copy2DStridesLvl0;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a := TNDAUt.Copy<Integer>(a[[NDISpan(0, -1, 2), NDIAll]]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));

  CheckEquals(1, m[0, 0]);
  CheckEquals(2, m[0, 1]);
  CheckEquals(3, m[0, 2]);

  CheckEquals(7, m[1, 0]);
  CheckEquals(8, m[1, 1]);
  CheckEquals(9, m[1, 2]);
end;

procedure TNDAUtTests.Copy2DStridesLvl1;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a := TNDAUt.Copy<Integer>(a[[NDIAll, NDISpan(0, -1, 2)]]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  for I := 0 to High(m) do
    CheckEquals(2, Length(m[I]));

  CheckEquals(1, m[0, 0]);
  CheckEquals(3, m[0, 1]);

  CheckEquals(4, m[1, 0]);
  CheckEquals(6, m[1, 1]);

  CheckEquals(7, m[2, 0]);
  CheckEquals(9, m[2, 1]);
end;

procedure TNDAUtTests.Copy2DStrides;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  a := TNDAUt.Copy<Integer>(a[[NDISpan(0, -1, 2), NDISpan(0, -1, 2)]]);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals(2, Length(m[0]));
  CheckEquals(2, Length(m[1]));

  CheckEquals(1, m[0, 0]);
  CheckEquals(3, m[0, 1]);

  CheckEquals(7, m[1, 0]);
  CheckEquals(9, m[1, 1]);
end;

procedure TNDAUtTests.FillVecByConst;
var a: INDArray<Integer>;
    v: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([0, 0, 0]);
  TNDAUt.Fill<Integer>(a, 1);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, v));
  CheckEquals(3, Length(v));
  CheckEquals([1, 1, 1], v);
end;

procedure TNDAUtTests.FillVecByVec;
var a, b: INDArray<Integer>;
    v: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([0, 0, 0]);
  b := TNDAUt.AsArray<Integer>([1, 2, 3]);
  TNDAUt.Fill<Integer>(a, b);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, v));
  CheckEquals(3, Length(v));
  CheckEquals([1, 2, 3], v);
end;

procedure TNDAUtTests.ReinterpretArray_Cmplx1D_Dbl1D;
var a: INDArray<TCmplx128>;
    b: INDArray<Double>;
    v: TArray<Double>;
begin
  a := TNDAUt.AsArray<TCmplx128>([Cmplx(1, 2), Cmplx(3, 4), Cmplx(5, 6)]);
  b := TNDAUt.View<Double>(a);

  CheckTrue(TNDAUt.TryAsDynArray<Double>(b, v));
  CheckEquals([1, 2, 3, 4, 5, 6], v, dTol);
end;

procedure TNDAUtTests.ReinterpretArray_Dbl1D_Cmplx1D;
var a: INDArray<Double>;
    b: INDArray<TCmplx128>;
    v: TArray<TCmplx128>;
begin
  a := TNDAUt.AsArray<Double>([1, 2, 3, 4, 5, 6]);
  b := TNDAUt.View<TCmplx128>(a);

  CheckTrue(TNDAUt.TryAsDynArray<TCmplx128>(b, v));
  CheckEquals(3, Length(v));
  CheckEquals(Cmplx(1, 2), v[0], dTol);
  CheckEquals(Cmplx(3, 4), v[1], dtol);
  CheckEquals(Cmplx(5, 6), v[2], dTol);
end;

procedure TNDAUtTests.ReinterpretArray_Cmplx2D_Dbl2D;
var a: INDArray<TCmplx128>;
    b: INDArray<Double>;
    m: TArray<TArray<Double>>;
begin
  a := TNDAUt.AsArray<TCmplx128>([[Cmplx(1, 2)], [Cmplx(3, 4)], [Cmplx(5, 6)]]);
  b := TNDAUt.View<Double>(a);

  CheckTrue(TNDAUt.TryAsDynArray2D<Double>(b, m));
  CheckEquals(3, Length(m));
  CheckEquals([1, 2], m[0], dTol);
  CheckEquals([3, 4], m[1], dTol);
  CheckEquals([5, 6], m[2], dTol);
end;

procedure TNDAUtTests.ReinterpretArray_Dbl2D_Cmplx2D;
var a: INDArray<Double>;
    b: INDArray<TCmplx128>;
    m: TArray<TArray<TCmplx128>>;
begin
  a := TNDAUt.AsArray<Double>([[1, 2], [3, 4], [5, 6]]);
  b := TNDAUt.View<TCmplx128>(a);

  CheckTrue(TNDAUt.TryAsDynArray2D<TCmplx128>(b, m));
  CheckEquals(3, Length(m));
  CheckEquals(Cmplx(1, 2), m[0, 0], dTol);
  CheckEquals(Cmplx(3, 4), m[1, 0], dTol);
  CheckEquals(Cmplx(5, 6), m[2, 0], dTol);
end;

{$endregion}

{$region 'TBinMapTests'}

type
  TNDAUt = class(panda.Arrays.TNDAUt)
  end;

// A <- Fb(A, B) = 2*A - B
procedure Fb(N: NativeInt; A: PByte; IncA: NativeInt; B: PByte; IncB: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  if IncB = 0 then begin
    s := PInteger(B)^;
    pEnd := A + N * IncA;
    while A < pEnd do begin
      PInteger(A)^  := 2*PInteger(A)^ - s;
      Inc(A, IncA);
    end;

    exit;
  end;

  pEnd := A + N * IncA;
  while A < pEnd do begin
    PInteger(A)^ := 2*PInteger(A)^ - PInteger(B)^;
    Inc(A, IncA);
    Inc(B, IncB);
  end;
end;

// B <- Fa(A, B) = 2*A - B
procedure Fa(N: NativeInt; A: PByte; IncA: NativeInt; B: PByte; IncB: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  if IncA = 0 then begin
    s := PInteger(A)^;
    pEnd := B + N * IncB;
    while B < pEnd do begin
      PInteger(B)^  := 2*s - PInteger(B)^;
      Inc(B, IncB);
    end;

    exit;
  end;

  pEnd := A + N * IncA;
  while A < pEnd do begin
    PInteger(B)^ := 2*PInteger(A)^ - PInteger(B)^;
    Inc(A, IncA);
    Inc(B, IncB);
  end;
end;

procedure TBinMapTests.TestCompatibleQ;
var s0, s1, s: TNDAShape;
begin
  s0 := TNDAShape.Create(8, 1, 6, 1);
  s1 := TNDAShape.Create(   7, 1, 5);

  CheckTrue(CompatibleQ([s0, s1], s));

  CheckEquals(4, Length(s));
  CheckEquals([8, 7, 6, 5], s);
end;

procedure TBinMapTests.TestCompatibleQ_NotComp;
var s0, s1, s: TNDAShape;
begin
  s0 := TNDAShape.Create(2, 3, 2);
  s1 := TNDAShape.Create(2, 2, 1);

  CheckFalse(CompatibleQ([s0, s1], s));
end;

procedure TBinMapTests.TestCompatibleQ_4Arr;
var s0, s1, s2, s3, s: TNDAShape;
begin
  s0 := TNDAShape.Create(   6, 7);
  s1 := TNDAShape.Create(5, 6, 1);
  s2 := TNDAShape.Create(      7);
  s3 := TNDAShape.Create(5, 1, 7);

  CheckTrue(CompatibleQ([s0, s1, s2, s3], s));

  CheckEquals(3, Length(s));
  CheckEquals([5, 6, 7], s);
end;

procedure TBinMapTests.TestContinguousQ_Vec;
var s, str: TNDAShape;
begin
  s := TNDAShape.Create(3);
  str := TNDAShape.Create(8);
  CheckTrue(ContiguousQ(8, s, str));
  CheckFalse(ContiguousQ(4, s, str));
end;

procedure TBinMapTests.TestContinguousQ_Mat;
var s, str: TNDAShape;
begin
  s := TNDAShape.Create(2, 3);
  str := TNDAShape.Create(24, 8);
  CheckTrue(ContiguousQ(8, s, str));
  CheckFalse(ContiguousQ(4, s, str));

  str := TNDAShape.Create(30, 8);
  CheckFalse(ContiguousQ(8, s, str));
end;

procedure TBinMapTests.Scalar_Scalar;
var a: INDArray<Integer>;
    s: Integer;
begin
  a := TNDAUt.Scalar<Integer>(1);
  TNDAUt.MapR<Integer>(a, 2, Fb);

  CheckTrue(TNDAUt.TryAsScalar<Integer>(a, s));
  CheckEquals(0, s);
end;

procedure TBinMapTests.CCArr1D_Scalar;
var a: INDArray<Integer>;
    v: TArray<Integer>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3]);
  TNDAUt.MapR<Integer>(a, 2, Fb);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, v));
  CheckEquals(3, Length(v));
  for I := 0 to High(v) do
    CheckEquals(2 * (I + 1) - 2, v[I]);
end;

procedure TBinMapTests.Arr1D_Scalar;
var a: INDArray<Integer>;
    v: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5]);
  TNDAUt.MapR<Integer>(a[[NDIAll(2)]], 2, Fb);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, v));
  CheckEquals(5, Length(v));
  CheckEquals(0, v[0]);
  CheckEquals(2, v[1]);
  CheckEquals(4, v[2]);
  CheckEquals(4, v[3]);
  CheckEquals(8, v[4]);
end;

procedure TBinMapTests.CCLvl1Arr2D_Scalar;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I: Integer;
begin
  a := iRng2NDA([3, 3]);
  TNDAUt.MapR<Integer>(a[[NDIAll(2)]], 2, Fb);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  CheckEquals(3, Length(m[0]));
  for I := 0 to High(m[0]) do
    CheckEquals(2 * (I + 1) - 2, m[0, I]);

  CheckEquals(3, Length(m[1]));
  for I := 0 to High(m[1]) do
    CheckEquals(I + 4, m[1, I]);

  CheckEquals(3, Length(m[2]));
  for I := 0 to High(m[2]) do
    CheckEquals(2 * (I + 7) - 2, m[2, I]);
end;

procedure TBinMapTests.Arr2D_Scalar;
var a: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I: Integer;
begin
  a := iRng2NDA([3, 3]);
  TNDAUt.MapR<Integer>(a[[NDIAll(2), NDIAll(2)]], 2, Fb);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  for I := 0 to High(m) do
    CheckEquals(3, Length(m[I]));

  CheckEquals(0,  m[0, 0]);
  CheckEquals(2,  m[0, 1]);
  CheckEquals(4,  m[0, 2]);

  CheckEquals(4,  m[1, 0]);
  CheckEquals(5,  m[1, 1]);
  CheckEquals(6,  m[1, 2]);

  CheckEquals(12, m[2, 0]);
  CheckEquals(8,  m[2, 1]);
  CheckEquals(16, m[2, 2]);
end;

procedure TBinMapTests.CCArr2D_CCArr2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[3, 2, 1], [6, 5, 4]]);
  b := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  TNDAUt.MapR(a, b, Fb);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));

  CheckEquals(5,  m[0, 0]);
  CheckEquals(2,  m[0, 1]);
  CheckEquals(-1, m[0, 2]);

  CheckEquals(8,  m[1, 0]);
  CheckEquals(5,  m[1, 1]);
  CheckEquals(2,  m[1, 2]);
end;

procedure TBinMapTests.CCArr2D_CCLvl1Arr2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[3, 2, 1], [6, 5, 4]]);
  b := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  TNDAUt.MapR(a, b[[NDIAll(2)]], Fb);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));

  CheckEquals(5,  m[0, 0]);
  CheckEquals(2,  m[0, 1]);
  CheckEquals(-1, m[0, 2]);

  CheckEquals(5,  m[1, 0]);
  CheckEquals(2,  m[1, 1]);
  CheckEquals(-1, m[1, 2]);
end;

procedure TBinMapTests.CCArr2D_Arr2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[2, 1], [4, 3]]);
  b := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  TNDAUt.MapR(a, b[[NDIAll, NDIAll(2)]], Fb);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals(2, Length(m[0]));
  CheckEquals(2, Length(m[1]));

  CheckEquals(3,  m[0, 0]);
  CheckEquals(-1, m[0, 1]);

  CheckEquals(4,  m[1, 0]);
  CheckEquals(0,  m[1, 1]);
end;

procedure TBinMapTests.CCLvl1Arr2D_CCLvl1Arr2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[3, 2, 1], [6, 5, 4], [9, 8, 7]]);
  a := a[[NDIAll(2)]];
  b := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := b[[NDIAll(2)]];
  TNDAUt.MapR(a, b, Fb);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));

  CheckEquals(5,  m[0, 0]);
  CheckEquals(2,  m[0, 1]);
  CheckEquals(-1, m[0, 2]);

  CheckEquals(11, m[1, 0]);
  CheckEquals(8,  m[1, 1]);
  CheckEquals(5,  m[1, 2]);
end;

procedure TBinMapTests.Arr2D_Arr2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[3, 2, 1], [6, 5, 4], [9, 8, 7]]);
  a := a[[NDIAll(2), NDIAll(2)]];
  b := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := b[[NDIAll(2), NDIAll(2)]];
  TNDAUt.MapR(a, b, Fb);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals(2, Length(m[0]));
  CheckEquals(2, Length(m[1]));

  CheckEquals(5,  m[0, 0]);
  CheckEquals(-1, m[0, 1]);

  CheckEquals(11, m[1, 0]);
  CheckEquals(5,  m[1, 1]);
end;

procedure TBinMapTests.Arr1D_ScalarAsArr;
var a, b: INDArray<Integer>;
    v: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3]);
  b := TNDAUt.Scalar<Integer>(4);
  TNDAUt.MapR(a, b, Fb);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, v));
  CheckEquals(3, Length(v));

  CheckEquals(-2, v[0]);
  CheckEquals(0,  v[1]);
  CheckEquals(2,  v[2]);
end;

procedure TBinMapTests.CCArr2D_CCArr1D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[3, 2, 1], [6, 5, 4]]);
  b := TNDAUt.AsArray<Integer>([1, 2, 3]);
  TNDAUt.MapR(a, b, Fb);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(2, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));

  CheckEquals(5,  m[0, 0]);
  CheckEquals(2,  m[0, 1]);
  CheckEquals(-1, m[0, 2]);

  CheckEquals(11, m[1, 0]);
  CheckEquals(8,  m[1, 1]);
  CheckEquals(5,  m[1, 2]);
end;

procedure TBinMapTests.Scalar_CCArr1D;
var a: INDArray<Integer>;
    v: TArray<Integer>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3]);
  TNDAUt.MapL<Integer>(2, a, Fa);

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(a, v));
  CheckEquals(3, Length(v));
  for I := 0 to High(v) do
    CheckEquals(2 * 2 - (I + 1), v[I]);
end;

procedure TBinMapTests.CCArr1D_CCArr2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([3, 2, 1]);
  b := iRng2NDA([2, 3]);
  TNDAUt.MapL(a, b, Fa);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(2, Length(m));
  CheckEquals(3, Length(m[0]));
  CheckEquals(3, Length(m[1]));

  CheckEquals(5,  m[0, 0]);
  CheckEquals(2,  m[0, 1]);
  CheckEquals(-1, m[0, 2]);

  CheckEquals(2,  m[1, 0]);
  CheckEquals(-1, m[1, 1]);
  CheckEquals(-4, m[1, 2]);
end;

procedure TBinMapTests.CCArr1D_CCLvl1Arr2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([3, 2, 1]);
  b := iRng2NDA([3, 3]);
  TNDAUt.MapL(a, b[[NDIAll(2), NDIAll]], Fa);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(3, Length(m));
  for I := 0 to High(m) do
    CheckEquals(3, Length(m[I]));

  CheckEquals(5,  m[0, 0]);
  CheckEquals(2,  m[0, 1]);
  CheckEquals(-1, m[0, 2]);

  CheckEquals(4,  m[1, 0]);
  CheckEquals(5,  m[1, 1]);
  CheckEquals(6,  m[1, 2]);

  CheckEquals(-1, m[2, 0]);
  CheckEquals(-4, m[2, 1]);
  CheckEquals(-7, m[2, 2]);
end;

procedure TBinMapTests.CCArr1D_Arr2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([3, 1]);
  b := iRng2NDA([3, 3]);
  TNDAUt.MapL(a, b[[NDIAll(2), NDIAll(2)]], Fa);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(3, Length(m));
  for I := 0 to High(m) do
    CheckEquals(3, Length(m[I]));

  CheckEquals(5,  m[0, 0]);
  CheckEquals(2,  m[0, 1]);
  CheckEquals(-1, m[0, 2]);

  CheckEquals(4,  m[1, 0]);
  CheckEquals(5,  m[1, 1]);
  CheckEquals(6,  m[1, 2]);

  CheckEquals(-1, m[2, 0]);
  CheckEquals(8,  m[2, 1]);
  CheckEquals(-7, m[2, 2]);
end;

procedure TBinMapTests.Arr1D_Arr2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I: Integer;
begin
  a := TNDAUt.AsArray<Integer>([3, 2, 1]);
  b := iRng2NDA([3, 3]);
  TNDAUt.MapL(a[[NDIAll(2)]], b[[NDIAll(2), NDIAll(2)]], Fa);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(3, Length(m));
  for I := 0 to High(m) do
    CheckEquals(3, Length(m[I]));

  CheckEquals(5,  m[0, 0]);
  CheckEquals(2,  m[0, 1]);
  CheckEquals(-1, m[0, 2]);

  CheckEquals(4,  m[1, 0]);
  CheckEquals(5,  m[1, 1]);
  CheckEquals(6,  m[1, 2]);

  CheckEquals(-1, m[2, 0]);
  CheckEquals(8,  m[2, 1]);
  CheckEquals(-7, m[2, 2]);
end;

procedure TBinMapTests.Arr2D_Arr1D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
    I: Integer;
begin
  a := iRng2NDA([3, 3]);
  b := TNDAUt.AsArray<Integer>([3, 2, 1]);
  TNDAUt.MapR(a[[NDIAll(2), NDIAll(2)]], b[[NDIAll(2)]], Fb);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  for I := 0 to High(m) do
    CheckEquals(3, Length(m[I]));

  CheckEquals(-1, m[0, 0]);
  CheckEquals(2,  m[0, 1]);
  CheckEquals(5,  m[0, 2]);

  CheckEquals(4,  m[1, 0]);
  CheckEquals(5,  m[1, 1]);
  CheckEquals(6,  m[1, 2]);

  CheckEquals(11, m[2, 0]);
  CheckEquals(8,  m[2, 1]);
  CheckEquals(17, m[2, 2]);
end;

procedure TBinMapTests.Arr1D_Arr2DInv;
var a, b: INDArray<Integer>;
begin
  a := TNDAUt.Full<Integer>([3], 0);
  b := iRng2NDA([3, 2]);

  ExpectedException := ENDAMapError;
  TNDAUt.MapL(a, b, Fa);
end;

procedure TBinMapTests.CCArr2D_ColVec;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := TNDAUt.AsArray<Integer>([[1], [2], [3]]);

  TNDAUt.MapR(a, b, Fb);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(a, m));
  CheckEquals(3, Length(m));
  CheckEquals([1,   3,  5], m[0]);
  CheckEquals([6,   8, 10], m[1]);
  CheckEquals([11, 13, 15], m[2]);
end;

procedure TBinMapTests.ColVec_CCArr2D;
var a, b: INDArray<Integer>;
    m: TArray<TArray<Integer>>;
begin
  a := TNDAUt.AsArray<Integer>([[1], [2], [3]]);
  b := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);

  TNDAUt.MapL(a, b, Fa);

  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(b, m));
  CheckEquals(3, Length(m));
  CheckEquals([ 1,  0, -1], m[0]);
  CheckEquals([ 0, -1, -2], m[1]);
  CheckEquals([-1, -2, -3], m[2]);
end;

procedure TBinMapTests.ColVec_CCArr2D_invalidRMap;
var a, b: INDArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([[1], [2], [3]]);
  b := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);

  ExpectedException := ENDAMapError;

  TNDAUt.MapR(a, b, Fb);
end;

procedure TBinMapTests.CCArr3D_ColVec;
var a, b: INDArray<Integer>;
    t: TArray<TArray<TArray<Integer>>>;
begin
  a := TNDAUt.AsArray<Integer>([[[1, 2, 3], [4, 5, 6]], [[7, 8, 9], [10, 11, 12]]]);
  b := TNDAUt.AsArray<Integer>([[1], [2]]);

  TNDAUt.MapR(a, b, Fb);

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(a, t));
  CheckEquals(2, Length(t));

  CheckEquals([ 1,  3,  5], t[0, 0]);
  CheckEquals([ 6,  8, 10], t[0, 1]);

  CheckEquals([13, 15, 17], t[1, 0]);
  CheckEquals([18, 20, 22], t[1, 1]);
end;

procedure TBinMapTests.ColVec_CCArr3D;
var a, b: INDArray<Integer>;
    t: TArray<TArray<TArray<Integer>>>;
begin
  a := TNDAUt.AsArray<Integer>([[1], [2]]);
  b := TNDAUt.AsArray<Integer>([[[1, 2, 3], [4, 5, 6]], [[7, 8, 9], [10, 11, 12]]]);

  TNDAUt.MapL(a, b, Fa);

  CheckTrue(TNDAUt.TryAsDynArray3D<Integer>(b, t));
  CheckEquals(2, Length(t));

  CheckEquals([ 1,  0, -1], t[0, 0]);
  CheckEquals([ 0, -1, -2], t[0, 1]);

  CheckEquals([-5, -6, -7], t[1, 0]);
  CheckEquals([-6, -7, -8], t[1, 1]);
end;



{$endregion}

{$region 'TFncMapTests'}

// Res <- F2(A, B) = 2*A < B
procedure F2(N: NativeInt; A: PByte; IncA: NativeInt; B: PByte; IncB: NativeInt;
  Res: PByte; IncRes: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  if IncA = 0 then begin
    s := PInteger(A)^;
    pEnd := B + N * IncB;
    while B < pEnd do begin
      PBoolean(Res)^  := 2*s < PInteger(B)^;
      Inc(B, IncB);
      Inc(Res, IncRes);
    end;

    exit;
  end;

  if IncB = 0 then begin
    s := PInteger(B)^;
    pEnd := A + N * IncA;
    while A < pEnd do begin
      PBoolean(Res)^ := 2*PInteger(A)^ < s;
      Inc(A, IncA);
      Inc(Res, IncRes);
    end;

    exit;
  end;

  pEnd := A + N * IncA;
  while A < pEnd do begin
    PBoolean(Res)^ := 2*PInteger(A)^ < PInteger(B)^;
    Inc(A, IncA);
    Inc(B, IncB);
    Inc(Res, IncRes);
  end;
end;

procedure TFncMapTests.Scalar_Arr2D;
var a: INDArray<Integer>;
    c, res: INDArray<Boolean>;
    m: TArray<TArray<Boolean>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  c := TNDAUt.Full<Boolean>([3, 3], False);
  res := c[[NDIAll(2), NDIAll(2)]];

  TNDAUt.Map<Integer, Integer, Boolean>(1, a[[NDIAll(2), NDIAll(2)]], res, F2);

  CheckTrue(TNDAUt.TryAsDynArray2D<Boolean>(res, m));
  CheckEquals([False, True], m[0]);
  CheckEquals([True,  True], m[1]);
end;

procedure TFncMapTests.Scalar_CArr2D;
var a: INDArray<Integer>;
    res: INDArray<Boolean>;
    m: TArray<TArray<Boolean>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2], [3, 4]]);
  res := TNDAUt.Full<Boolean>([2, 2], False);

  TNDAUt.Map<Integer, Integer, Boolean>(1, a, res, F2);

  CheckTrue(TNDAUt.TryAsDynArray2D<Boolean>(res, m));
  CheckEquals([False, False], m[0]);
  CheckEquals([True,  True ], m[1]);
end;


procedure TFncMapTests.Arr2D_Scalar;
var a: INDArray<Integer>;
    c, res: INDArray<Boolean>;
    m: TArray<TArray<Boolean>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  c := TNDAUt.Full<Boolean>([3, 3], False);
  res := c[[NDIAll(2), NDIAll(2)]];

  TNDAUt.Map<Integer, Integer, Boolean>(a[[NDIAll(2), NDIAll(2)]], 10, res, F2);

  CheckTrue(TNDAUt.TryAsDynArray2D<Boolean>(res, m));
  CheckEquals([True,  True ], m[0]);
  CheckEquals([False, False], m[1]);
end;

procedure TFncMapTests.Arr2D_Arr2D;
var a, b: INDArray<Integer>;
    c, res: INDArray<Boolean>;
    m: TArray<TArray<Boolean>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := TNDAUt.AsArray<Integer>([[1, 4, 9], [4, 10, 18], [7, 16, 27]]);
  c := TNDAUt.Full<Boolean>([3, 3], False);
  res := c[[NDIAll(2), NDIAll(2)]];

  TNDAUt.Map<Integer, Integer, Boolean>(a[[NDIAll(2), NDIAll(2)]], b[[NDIAll(2), NDIAll(2)]], res, F2);

  CheckTrue(TNDAUt.TryAsDynArray2D<Boolean>(res, m));
  CheckEquals([False, True], m[0]);
  CheckEquals([False, True], m[1]);
end;

procedure TFncMapTests.Arr1D_Arr2D;
var a, b: INDArray<Integer>;
    c, res: INDArray<Boolean>;
    m: TArray<TArray<Boolean>>;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3]);
  b := TNDAUt.AsArray<Integer>([[1, 4, 9], [4, 10, 18], [7, 16, 27]]);
  c := TNDAUt.Full<Boolean>([3, 3], False);
  res := c[[NDIAll(2), NDIAll(2)]];

  TNDAUt.Map<Integer, Integer, Boolean>(a[[NDIAll(2)]], b[[NDIAll(2), NDIAll(2)]], res, F2);

  CheckTrue(TNDAUt.TryAsDynArray2D<Boolean>(res, m));
  CheckEquals([False, True], m[0]);
  CheckEquals([True,  True], m[1]);
end;

procedure TFncMapTests.Arr2D_Arr1D;
var a, b: INDArray<Integer>;
    c, res: INDArray<Boolean>;
    m: TArray<TArray<Boolean>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := TNDAUt.AsArray<Integer>([9, 8, 7]);
  c := TNDAUt.Full<Boolean>([3, 3], False);
  res := c[[NDIAll(2), NDIAll(2)]];

  TNDAUt.Map<Integer, Integer, Boolean>(a[[NDIAll(2), NDIAll(2)]], b[[NDIAll(2)]], res, F2);

  CheckTrue(TNDAUt.TryAsDynArray2D<Boolean>(res, m));
  CheckEquals([True,  True ], m[0]);
  CheckEquals([False, False], m[1]);
end;

procedure TFncMapTests.Arr2DRev_Arr2D;
var a, b: INDArray<Integer>;
    res: INDArray<Boolean>;
    m: TArray<TArray<Boolean>>;
begin
  a := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);
  b := TNDAUt.AsArray<Integer>([[1, 4, 9], [4, 10, 18], [7, 16, 27]]);
  res := TNDAUt.Full<Boolean>([3, 3], False);

  TNDAUt.Map<Integer, Integer, Boolean>(a[[NDIAll(-1)]], b, res, F2);

  CheckTrue(TNDAUt.TryAsDynArray2D<Boolean>(res, m));
  CheckEquals(3, Length(m));
  CheckEquals([False, False, False], m[0]);
  CheckEquals([False, False,  True], m[1]);
  CheckEquals([ True,  True,  True], m[2]);
end;

{$endregion}

{$region 'TNDACvtTests'}

procedure TNDACvtTests.CheckImageConversion<T, U>(const aSource: array of T;
  const aExpected: array of U);
var source: INDArray<T>;
    actual, backing: INDArray<U>;
    I: NativeInt;
begin
  source := TNDAUt.AsArray<T>(aSource);

  actual := TNDAUt.AsType<U>(source);

  I := 0;
  while I < Length(aExpected) do begin
    CheckTrue(CompareMem(actual.Data + I * SizeOf(U), @aExpected[I], SizeOf(U)));
    Inc(I);
  end;

  backing := TNDAUt.Empty<U>([2 * Length(aSource)]);
  actual := backing[[NDISpan(2 * (Length(aSource) - 1), 0, -2)]];
  source := source[[NDISpan(Length(aSource) - 1, 0, -1)]];

  CheckTrue(TNDAUt.TryAsType<U>(source, actual));

  CheckTrue(actual.Data = backing.Data + 2 * (Length(aSource) - 1) * SizeOf(U));
  I := 0;
  while I < Length(aExpected) do begin
    CheckTrue(CompareMem(backing.Data + 2 * I * SizeOf(U), @aExpected[I], SizeOf(U)));
    Inc(I);
  end;
end;

procedure TNDACvtTests.CvtUI8I32;
begin
  CheckImageConversion<Byte, Integer>([0, 1, 127, 128, 254, 255], [0, 1, 127, 128, 254, 255]);
end;

procedure TNDACvtTests.CvtUI8I64;
begin
  CheckImageConversion<Byte, Int64>([0, 1, 127, 128, 254, 255], [0, 1, 127, 128, 254, 255]);
end;

procedure TNDACvtTests.CvtUI16I32;
begin
  CheckImageConversion<Word, Integer>([0, 1, 255, 256, 32768, 65535], [0, 1, 255, 256, 32768, 65535]);
end;

procedure TNDACvtTests.CvtUI16I64;
begin
  CheckImageConversion<Word, Int64>([0, 1, 255, 256, 32768, 65535], [0, 1, 255, 256, 32768, 65535]);
end;

procedure TNDACvtTests.CvtI32UI8;
begin
  CheckImageConversion<Integer, Byte>(
    [Low(Integer), -1, 0, 1, 254, 255, 256, High(Integer)],
    [0, 0, 0, 1, 254, 255, 255, 255]);
end;

procedure TNDACvtTests.CvtI32UI16;
begin
  CheckImageConversion<Integer, Word>(
    [Low(Integer), -1, 0, 1, 65534, 65535, 65536, High(Integer)],
    [0, 0, 0, 1, 65534, 65535, 65535, 65535]);
end;

procedure TNDACvtTests.CvtI64UI8;
begin
  CheckImageConversion<Int64, Byte>(
    [Low(Int64), -1, 0, 1, 254, 255, 256, High(Int64)],
    [0, 0, 0, 1, 254, 255, 255, 255]);
end;

procedure TNDACvtTests.CvtI64UI16;
begin
  CheckImageConversion<Int64, Word>(
    [Low(Int64), -1, 0, 1, 65534, 65535, 65536, High(Int64)],
    [0, 0, 0, 1, 65534, 65535, 65535, 65535]);
end;

procedure TNDACvtTests.CvtF64UI8;
begin
  CheckImageConversion<Double, Byte>(
    [-1E300, -1, 0, 0.5, 1.5, 2.5, 254.5, 255, 1E300],
    [0, 0, 0, 0, 2, 2, 254, 255, 255]);
end;

procedure TNDACvtTests.CvtF64UI16;
begin
  CheckImageConversion<Double, Word>(
    [-1E300, -1, 0, 0.5, 1.5, 2.5, 65534.5, 65535, 1E300],
    [0, 0, 0, 0, 2, 2, 65534, 65535, 65535]);
end;

procedure TNDACvtTests.CvtI64F32;
var values: TArray<Int64>;
    expected: TArray<Single>;
    v: Double;
    I: NativeInt;
begin
  values := TArray<Int64>.Create(Low(Int64), -1, 0, 1,
    (Int64(1) shl 62) + (Int64(1) shl 38) + 1, High(Int64));
  SetLength(expected, Length(values));
  I := 0;
  while I < Length(values) do begin
    v := values[I];
    expected[I] := v;
    Inc(I);
  end;

  CheckImageConversion<Int64, Single>(values, expected);

  // The Double intermediate rounds this value to the exact Single midpoint.
  CheckImageConversion<Int64, Single>(
    [(Int64(1) shl 62) + (Int64(1) shl 38) + 1], [Single(Int64(1) shl 62)]);
end;



procedure TNDACvtTests.CvtF32F64;
var a: INDArray<Single>;
    b: INDArray<Double>;
    v: TArray<Double>;
begin
  a := TNDAUt.AsArray<Single>([1, 2, 3]);
  b := TNDAUt.AsType<Double>(a);
  CheckTrue(TNDAUt.TryAsDynArray<Double>(b, v));

  CheckEquals([1, 2, 3], v);
end;

procedure TNDACvtTests.TryCvtI32I64_NullRes;
var a: INDArray<Integer>;
    b: INDArray<Int64>;
    v: TArray<Int64>;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3]);

  CheckTrue(TNDAUt.TryAsType<Int64>(a, b));

  CheckTrue(TNDAUt.TryAsDynArray<Int64>(b, v));
  CheckEquals([1, 2, 3], v);
end;

procedure TNDACvtTests.TryCvtI32I64_NotNullRes;
var a: INDArray<Integer>;
    b: INDArray<Int64>;
    v: TArray<Int64>;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3]);
  b := TNDAUt.Empty<Int64>(a.Shape);

  CheckTrue(TNDAUt.TryAsType<Int64>(a, b));

  CheckTrue(TNDAUt.TryAsDynArray<Int64>(b, v));
  CheckEquals([1, 2, 3], v);
end;

procedure TNDACvtTests.TryCvtI32I32_NullRes;
var a, b: INDArray<Integer>;
    v: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3]);

  CheckTrue(TNDAUt.TryAsType<Integer>(a, b));

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, v));
  CheckEquals([1, 2, 3], v);
end;

procedure TNDACvtTests.TryCvtI32I32_NotNullRes;
var a, b: INDArray<Integer>;
    v: TArray<Integer>;
begin
  a := TNDAUt.AsArray<Integer>([1, 2, 3]);
  b := TNDAUt.Empty<Integer>(a.Shape);

  CheckTrue(TNDAUt.TryAsType<Integer>(a, b));

  CheckTrue(TNDAUt.TryAsDynArray<Integer>(b, v));
  CheckEquals([1, 2, 3], v);
end;

{$endregion}

initialization

  RegisterTest(TManagedBufferTests.Suite);
  RegisterTest(TArrayTests.Suite);
  RegisterTest(TIndicesTests.Suite);
  RegisterTest(TNDAItTests.Suite);
  RegisterTest(TNDASliceItTests.Suite);
  RegisterTest(TNDASliceItChainTests.Suite);
  RegisterTest(TNDIdxItTests.Suite);
  RegisterTest(TNDIdxSetTests.Suite);
  RegisterTest(TNDAUtTests.Suite);
  RegisterTest(TBinMapTests.Suite);
  RegisterTest(TFncMapTests.Suite);
  RegisterTest(TNDACvtTests.Suite);

end.
