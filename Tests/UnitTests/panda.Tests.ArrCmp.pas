unit panda.Tests.ArrCmp;

interface

uses
    TestFramework
  , panda.Intfs
  , panda.Arrays
  , panda.ArrCmp
  , panda.Arithmetic
  , panda.Tests.NDATestCase
  , System.SysUtils
  , System.Math
  ;

type
  TArrCmpTests = class(TNDATestCase)
  protected const
    stol = 1e-6;
  published
    procedure MaxSV_1D_Cont_F32;
    procedure MaxSV_1D_F32;
    procedure MaxVV_1D_Cont_F32;
    procedure MaxVV_1D_F32;
    procedure MaxReversedDestination;
    procedure ThresholdReversedDestination;
  end;

  TTensorCmpTests = class(TNDATestCase)
  published
    procedure EqualOp_I32_VV;
    procedure NotEqualOp_I32_VV;
    procedure LessThanOp_I32_VV;
    procedure LessThanOrEqualOp_I32_VV;
    procedure GreaterThanOp_I32_VV;
    procedure GreaterThanOrEqualOp_I32_VV;

    procedure GreaterThanOp_I32_VS;
    procedure EqualReversedRows;
    procedure GreaterThanReversedRows;
  end;

  TTensorMaskingTests = class(TNDATestCase)
  published
    procedure Masking1D_I32;
    procedure Masking2D_I32;
  end;

  TRangeTests = class(TNDATestCase)
  published
    procedure InclusiveBounds;
    procedure NonfiniteValues;
    procedure ScalarAndEmpty;
    procedure ReversedMatrix;
  end;

  TIsFiniteTests = class(TNDATestCase)
  published
    procedure IsFinite_F64_S;
    procedure IsFinite_F64_V;
    procedure IsFinite_F64_M;
  end;

implementation

{$region 'TArrCmpTests'}

procedure TArrCmpTests.MaxSV_1D_Cont_F32;
var x, res: INDArray<Single>;
    v: TArray<Single>;
begin
  x := TNDAUt.AsArray<Single>([1, 2, 3]);
  res := TNDAUt.Empty<Single>([3]);

  ndaMax(2.5, x, res);

  CheckTrue(TNDAUt.TryAsDynArray<Single>(res, v));
  CheckEquals([2.5, 2.5, 3], v, stol);
end;

procedure TArrCmpTests.MaxSV_1D_F32;
var x, res, resView: INDArray<Single>;
    v: TArray<Single>;
begin
  x := TNDAUt.AsArray<Single>([1, 2, 3, 4, 5]);
  res := TNDAUt.Full<Single>([5], 0);
  resView := res[[NDIAll(2)]];

  ndaMax(2.5, x[[NDIAll(2)]], resView);

  CheckTrue(TNDAUt.TryAsDynArray<Single>(res, v));
  CheckEquals([2.5, 0, 3, 0, 5], v, stol);
end;

procedure TArrCmpTests.MaxVV_1D_Cont_F32;
var x, y, res: INDArray<Single>;
    v: TArray<Single>;
begin
  x := TNDAUt.AsArray<Single>([1, 2, 3]);
  y := TNDAUt.AsArray<Single>([3, 2, 1]);

  ndaMax(x, y, res);

  CheckTrue(TNDAUt.TryAsDynArray<Single>(res, v));
  CheckEquals([3, 2, 3], v, stol);
end;

procedure TArrCmpTests.MaxVV_1D_F32;
var x, y, res, resView: INDArray<Single>;
    v: TArray<Single>;
begin
  x := TNDAUt.AsArray<Single>([1, 2, 3, 4, 5]);
  y := TNDAUt.AsArray<Single>([5, 4, 3, 2, 1]);
  res := TNDAUt.Full<Single>([5], 0);
  resView := res[[NDIAll(2)]];

  ndaMax(x[[NDIAll(2)]], y[[NDIAll(2)]], resView);

  CheckTrue(TNDAUt.TryAsDynArray<Single>(res, v));
  CheckEquals([5, 0, 3, 0, 5], v);
end;

{$endregion}

{$region 'TTensorCmpTests'}

procedure TTensorCmpTests.EqualOp_I32_VV;
var x, y: TTensorI32;
    res: TTensorBool;
    v: TArray<Boolean>;
begin
  x := TNDAUt.AsArray<Integer>([1, 2, 3]);
  y := TNDAUt.AsArray<Integer>([3, 2, 1]);

  res := (x = y);
  CheckTrue(TNDAUt.TryAsDynArray<Boolean>(res, v));
  CheckEquals([False, True, False], v);
end;

procedure TTensorCmpTests.NotEqualOp_I32_VV;
var x, y: TTensorI32;
    res: TTensorBool;
    v: TArray<Boolean>;
begin
  x := TNDAUt.AsArray<Integer>([1, 2, 3]);
  y := TNDAUt.AsArray<Integer>([3, 2, 1]);

  res := (x <> y);
  CheckTrue(TNDAUt.TryAsDynArray<Boolean>(res, v));
  CheckEquals([True, False, True], v);
end;

procedure TTensorCmpTests.LessThanOp_I32_VV;
var x, y: TTensorI32;
    res: TTensorBool;
    v: TArray<Boolean>;
begin
  x := TNDAUt.AsArray<Integer>([1, 2, 3]);
  y := TNDAUt.AsArray<Integer>([3, 2, 1]);

  res := (x < y);
  CheckTrue(TNDAUt.TryAsDynArray<Boolean>(res, v));
  CheckEquals([True, False, False], v);
end;

procedure TTensorCmpTests.LessThanOrEqualOp_I32_VV;
var x, y: TTensorI32;
    res: TTensorBool;
    v: TArray<Boolean>;
begin
  x := TNDAUt.AsArray<Integer>([1, 2, 3]);
  y := TNDAUt.AsArray<Integer>([3, 2, 1]);

  res := (x <= y);
  CheckTrue(TNDAUt.TryAsDynArray<Boolean>(res, v));
  CheckEquals([True, True, False], v);
end;

procedure TTensorCmpTests.GreaterThanOp_I32_VV;
var x, y: TTensorI32;
    res: TTensorBool;
    v: TArray<Boolean>;
begin
  x := TNDAUt.AsArray<Integer>([1, 2, 3]);
  y := TNDAUt.AsArray<Integer>([3, 2, 1]);

  res := (x > y);
  CheckTrue(TNDAUt.TryAsDynArray<Boolean>(res, v));
  CheckEquals([False, False, True], v);
end;

procedure TTensorCmpTests.GreaterThanOrEqualOp_I32_VV;
var x, y: TTensorI32;
    res: TTensorBool;
    v: TArray<Boolean>;
begin
  x := TNDAUt.AsArray<Integer>([1, 2, 3]);
  y := TNDAUt.AsArray<Integer>([3, 2, 1]);

  res := (x >= y);
  CheckTrue(TNDAUt.TryAsDynArray<Boolean>(res, v));
  CheckEquals([False, True, True], v);
end;

procedure TTensorCmpTests.GreaterThanOp_I32_VS;
var x: TTensorI32;
    res: TTensorBool;
    v: TArray<Boolean>;
begin
  x := TNDAUt.AsArray<Integer>([1, 2, 3]);

  res := (x > 2);
  CheckTrue(TNDAUt.TryAsDynArray<Boolean>(res, v));
  CheckEquals([False, False, True], v);
end;

{$endregion}

{$region 'TTensorMaskingTests'}

procedure TTensorMaskingTests.Masking1D_I32;
var t: TTensorI32;
    v: TArray<Integer>;
begin
  t := TNDAUt.AsArray<Integer>([1, 2, 3, 4, 5, 4, 3, 2, 1]);

  t.MaskBy(t > 2);
  CheckTrue(TNDAUt.TryAsDynArray<Integer>(t, v));
  CheckEquals([0, 0, 3, 4, 5, 4, 3, 0, 0], v);
end;

procedure TTensorMaskingTests.Masking2D_I32;
var t: TTensorI32;
    m: TArray<TArray<Integer>>;
begin
  t := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6], [7, 8, 9]]);

  t.MaskBy((t > 2) and (t < 8));
  CheckTrue(TNDAUt.TryAsDynArray2D<Integer>(t, m));
  CheckEquals([0, 0, 3], m[0]);
  CheckEquals([4, 5, 6], m[1]);
  CheckEquals([7, 0, 0], m[2]);
end;

{$endregion}

{$region 'TRangeTests'}

procedure TRangeTests.InclusiveBounds;
var A: INDArray<Double>;
begin
  A := TNDAUt.AsArray<Double>([-2, 0, 2]);

  CheckTrue(ndaAllInRange(A, -2, 2));
  CheckFalse(ndaAllInRange(A, -1, 2));
  CheckFalse(ndaAllInRange(A, -2, 1));
end;

procedure TRangeTests.NonfiniteValues;
begin
  CheckFalse(ndaAllInRange(TNDAUt.AsArray<Double>([NaN]), -1, 1));

  CheckFalse(ndaAllInRange(TNDAUt.AsArray<Double>([Infinity]), -1, 1));

  CheckFalse(ndaAllInRange(TNDAUt.AsArray<Double>([NegInfinity]), -1, 1));

  CheckTrue(ndaAllInRange(TNDAUt.AsArray<Double>([NegInfinity, Infinity]), NegInfinity, Infinity));
end;

procedure TRangeTests.ScalarAndEmpty;
begin
  CheckTrue(ndaAllInRange(TNDAUt.Scalar<Double>(2), 2, 2));

  CheckFalse(ndaAllInRange(TNDAUt.Scalar<Double>(3), 2, 2));
end;

procedure TRangeTests.ReversedMatrix;
var A, view: INDArray<Double>;
begin
  A := TNDAUt.AsArray<Double>([[1, 2, 3], [4, 5, 6]]);
  view := A[[NDISpan(1, 0, -1), NDISpan(2, 0, -1)]];

  CheckTrue(ndaAllInRange(view, 1, 6));
  CheckFalse(ndaAllInRange(view, 1, 5));
  CheckFalse(ndaAllInRange(view, 2, 6));
end;

{$endregion}

{$region 'TIsFiniteTests'}

procedure TIsFiniteTests.IsFinite_F64_S;
var s: INDArray<Double>;
begin
  s := TNDAUt.Scalar<Double>(3);
  CheckTrue(ndaAllIsFinite(s));

  s := TNDAUt.Scalar<Double>(Double.NaN);
  CheckFalse(ndaAllIsFinite(s));

  s := TNDAUt.Scalar<Double>(Double.PositiveInfinity);
  CheckFalse(ndaAllIsFinite(s));
end;

procedure TIsFiniteTests.IsFinite_F64_V;
var v: INDArray<Double>;
begin
  v := TNDAUt.AsArray<Double>([1, Double.NaN, 3, 4, 5, 6]);

  CheckFalse(ndaAllIsFinite(v));
  CheckTrue(ndaAllIsFinite(v[[NDIAll(2)]]));
end;

procedure TIsFiniteTests.IsFinite_F64_M;
var m: INDArray<Double>;
begin
  m := TNDAUt.AsArray<Double>([
    [1, 2, 3],
    [4, 5, 6],
    [7, Double.NaN, 9],
    [10, 11, 12],
    [Double.PositiveInfinity, 14, 15]
  ]);

  CheckFalse(ndaAllIsFinite(m));
  CheckTrue(ndaAllIsFinite(m[[NDISpan(0, 1)]]));
  CheckFalse(ndaAllIsFinite(m[[NDISpan(0, 2)]]));
  CheckFalse(ndaAllIsFinite(m[[NDISpan(-2, -1)]]));
  CheckTrue(ndaAllIsFinite(m[[NDISpan(1, 3, 2), NDIAll(2)]]));
end;

{$endregion}

{$region 'TArrCmpTests'}

procedure TArrCmpTests.MaxReversedDestination;
var A, B, base, R: INDArray<Single>;
begin
  A := TNDAUt.AsArray<Single>([1,2,3]);
  B := TNDAUt.AsArray<Single>([4,1,2]);
  base := TNDAUt.Full<Single>([5], 99);
  R := base[[NDISpan(4,0,-2)]];

  ndaMax(A, B, R);

  CheckEquals(4, R.GetItem([0]), 0);
  CheckEquals(2, R.GetItem([1]), 0);
  CheckEquals(3, R.GetItem([2]), 0);
  CheckEquals(99, base.GetItem([1]), 0);

  ndaMax(Single(3), A, R);

  CheckEquals(3, R.GetItem([0]), 0);
  CheckEquals(3, R.GetItem([1]), 0);
  CheckEquals(3, R.GetItem([2]), 0);
end;

procedure TArrCmpTests.ThresholdReversedDestination;
var A, base, R: INDArray<Byte>;
begin
  A := TNDAUt.AsArray<Byte>([1,2,3]);
  base := TNDAUt.Full<Byte>([5], 99);
  R := base[[NDISpan(4,0,-2)]];

  ndaThreshold(A, 2, R);

  CheckEquals(0, R.GetItem([0]));
  CheckEquals(0, R.GetItem([1]));
  CheckEquals(3, R.GetItem([2]));
  CheckEquals(99, base.GetItem([1]));
end;

{$endregion}

{$region 'TTensorCmpTests'}

procedure TTensorCmpTests.EqualReversedRows;
var base: INDArray<Integer>;
    A, B: TTensorI32;
    R: TTensorBool;
    m: TArray<TArray<Boolean>>;
begin
  base := TNDAUt.AsArray<Integer>([[1, 2, 3],[4, 5, 6]]);
  A := base[[NDISpan(1, 0, -1), NDIAll]];
  B := TNDAUt.AsArray<Integer>([[4, 0, 6],[0, 2, 0]]);

  R := (A = B);

  CheckTrue(TNDAUt.TryAsDynArray2D<Boolean>(R, m));
  CheckEquals([ True, False,  True], m[0]);
  CheckEquals([False,  True, False], m[1]);
end;

procedure TTensorCmpTests.GreaterThanReversedRows;
var base: INDArray<Integer>;
    A: TTensorI32;
    R: TTensorBool;
    I, J: Integer;
begin
  base := TNDAUt.AsArray<Integer>([[1, 2, 3], [4, 5, 6]]);
  A := base[[NDISpan(1, 0, -1), NDIAll]];

  R := (A > 3);

  for I := 0 to 1 do
    for J := 0 to 2 do
      CheckEquals(I = 0, R.NDA.GetItem([I,J]));
end;

{$endregion}

initialization

  RegisterTest(TArrCmpTests.Suite);
  RegisterTest(TTensorCmpTests.Suite);
  RegisterTest(TTensorMaskingTests.Suite);
  RegisterTest(TIsFiniteTests.Suite);
  RegisterTest(TRangeTests.Suite);

end.
