unit panda.Tests.TensorMath;

interface

uses
    SysUtils
  , Math
  , panda.Tests.NDATestCase
  , panda.Intfs
  , panda.Arrays
  , panda.Arithmetic
  , panda.Nums
  ;

type
  TTensorBackendTests = class(TNDATestCase)
  protected
    procedure CheckReal(const A: INDArray; const Expected: array of Double);
    procedure CheckComplex(const A: INDArray<TCmplx128>; const Expected: array of TCmplx128);
  published

    procedure ComplexDivisionStridedTS;
    procedure ComplexDivisionStridedST;
    procedure MixedDouble_Add_TS;
    procedure MixedDouble_Add_ST;
    procedure MixedDouble_Subtract_TS;
    procedure MixedDouble_Subtract_ST;
    procedure MixedDouble_Multiply_TS;
    procedure MixedDouble_Multiply_ST;
    procedure MixedDouble_Divide_TS;
    procedure MixedDouble_Divide_ST;
    procedure ConversionStrided;

    procedure ComplexDivisionIdentity;
    procedure ComplexDivisionStrided;
    procedure ComplexDivisionRealScalar;
    procedure MixedScalarPreservesSignedZero;
    procedure ConversionInteger;
    procedure ConversionInt64;
    procedure ConversionDouble;
    procedure TTensorI32_Add_TT;
    procedure TTensorI32_Add_TS;
    procedure TTensorI32_Add_ST;
    procedure TTensorI32_Subtract_TT;
    procedure TTensorI32_Subtract_TS;
    procedure TTensorI32_Subtract_ST;
    procedure TTensorI32_Multiply_TT;
    procedure TTensorI32_Multiply_TS;
    procedure TTensorI32_Multiply_ST;
    procedure TTensorI64_Add_TT;
    procedure TTensorI64_Add_TS;
    procedure TTensorI64_Add_ST;
    procedure TTensorI64_Subtract_TT;
    procedure TTensorI64_Subtract_TS;
    procedure TTensorI64_Subtract_ST;
    procedure TTensorI64_Multiply_TT;
    procedure TTensorI64_Multiply_TS;
    procedure TTensorI64_Multiply_ST;
    procedure TTensorF64_Add_TT;
    procedure TTensorF64_Add_TS;
    procedure TTensorF64_Add_ST;
    procedure TTensorF64_Subtract_TT;
    procedure TTensorF64_Subtract_TS;
    procedure TTensorF64_Subtract_ST;
    procedure TTensorF64_Multiply_TT;
    procedure TTensorF64_Multiply_TS;
    procedure TTensorF64_Multiply_ST;
    procedure TTensorF64_Divide_TT;
    procedure TTensorF64_Divide_TS;
    procedure TTensorF64_Divide_ST;
    procedure Complex_Add_TT;
    procedure Complex_Add_TS;
    procedure Complex_Add_ST;
    procedure Complex_Subtract_TT;
    procedure Complex_Subtract_TS;
    procedure Complex_Subtract_ST;
    procedure Complex_Multiply_TT;
    procedure Complex_Multiply_TS;
    procedure Complex_Multiply_ST;
    procedure Complex_Divide_TT;
    procedure Complex_Divide_TS;
    procedure Complex_Divide_ST;
    procedure MixedDouble_Add_Views_TS;
    procedure MixedDouble_Add_Views_ST;
    procedure MixedDouble_Subtract_Views_TS;
    procedure MixedDouble_Subtract_Views_ST;
    procedure MixedDouble_Multiply_Views_TS;
    procedure MixedDouble_Multiply_Views_ST;
    procedure MixedDouble_Divide_Views_TS;
    procedure MixedDouble_Divide_Views_ST;
  end;

implementation

procedure TTensorBackendTests.CheckReal(const A: INDArray; const Expected: array of Double);
var values: INDArray<Double>;
    I: Integer;
begin
  CheckTrue(A <> nil);
  values := TNDAUt.AsType<Double>(A);
  CheckEquals(Length(Expected), values.Size);
  for I := 0 to High(Expected) do
    CheckEquals(Expected[I], values.GetItem([I]), 1e-12);
end;

procedure TTensorBackendTests.CheckComplex(const A: INDArray<TCmplx128>;
  const Expected: array of TCmplx128);
var value: TCmplx128;
    I: Integer;
begin
  CheckTrue(A <> nil);
  CheckEquals(Length(Expected), A.Size);
  for I := 0 to High(Expected) do begin
    value := A.GetItem([I]);
    CheckEquals(Expected[I].Re, value.Re, 1e-12);
    CheckEquals(Expected[I].Im, value.Im, 1e-12);
  end;
end;

procedure TTensorBackendTests.ComplexDivisionIdentity;
var A, R: TTensorC128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1), Cmplx128(2,-3)]);

  R := A / A;

  CheckComplex(R, [Cmplx128(1,0), Cmplx128(1,0)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckComplex(A, [Cmplx128(1,1), Cmplx128(2,-3)]);
end;

procedure TTensorBackendTests.ComplexDivisionStrided;
var base: INDArray<TCmplx128>;
    A, B, R: TTensorC128;
begin
  base := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1), Cmplx128(5,8), Cmplx128(2,-3)]);
  A := base[[NDISpan(0,2,2)]];
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1), Cmplx128(3,2)]);

  R := A / B;

  CheckComplex(R, [Cmplx128(1,0), Cmplx128(0,-1)]);
end;

procedure TTensorBackendTests.ComplexDivisionRealScalar;
var A, R: TTensorC128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1), Cmplx128(2,-3)]);

  R := A / 2.0;

  CheckComplex(R, [Cmplx128(0.5,0.5), Cmplx128(1,-1.5)]);
end;

procedure TTensorBackendTests.MixedScalarPreservesSignedZero;
var A, R: TTensorC128;
    negativeZero: Double;
    value: TCmplx128;
begin
  PUInt64(@negativeZero)^ := UInt64($8000000000000000);
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,negativeZero)]);

  R := A + 2.0;
  value := R.NDA.GetItem([0]);

  CheckEquals(UInt64($8000000000000000), PUInt64(@value.Im)^);
end;

procedure TTensorBackendTests.ConversionInteger;
begin
  CheckComplex(TNDAUt.AsType<TCmplx128>(TNDAUt.AsArray<Integer>([1,-2])),
    [Cmplx128(1,0), Cmplx128(-2,0)]);
end;

procedure TTensorBackendTests.ConversionInt64;
begin
  CheckComplex(TNDAUt.AsType<TCmplx128>(TNDAUt.AsArray<Int64>([1,-2])),
    [Cmplx128(1,0), Cmplx128(-2,0)]);
end;

procedure TTensorBackendTests.ConversionDouble;
begin
  CheckComplex(TNDAUt.AsType<TCmplx128>(TNDAUt.AsArray<Double>([1.5,-2.5])),
    [Cmplx128(1.5,0), Cmplx128(-2.5,0)]);
end;

procedure TTensorBackendTests.TTensorI32_Add_TT;
var A, B, R: TTensorI32;
begin
  A := TNDAUt.AsArray<Integer>([6,8]);
  B := TNDAUt.AsArray<Integer>([2,4]);

  R := A + B;

  CheckReal(R.NDA, [8,12]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI32_Add_TS;
var A, B, R: TTensorI32;
begin
  A := TNDAUt.AsArray<Integer>([6,8]);
  B := TNDAUt.AsArray<Integer>([2,4]);

  R := A + Integer(2);

  CheckReal(R.NDA, [8,10]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI32_Add_ST;
var A, B, R: TTensorI32;
begin
  A := TNDAUt.AsArray<Integer>([6,8]);
  B := TNDAUt.AsArray<Integer>([2,4]);

  R := Integer(12) + B;

  CheckReal(R.NDA, [14,16]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI32_Subtract_TT;
var A, B, R: TTensorI32;
begin
  A := TNDAUt.AsArray<Integer>([6,8]);
  B := TNDAUt.AsArray<Integer>([2,4]);

  R := A - B;

  CheckReal(R.NDA, [4,4]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI32_Subtract_TS;
var A, B, R: TTensorI32;
begin
  A := TNDAUt.AsArray<Integer>([6,8]);
  B := TNDAUt.AsArray<Integer>([2,4]);

  R := A - Integer(2);

  CheckReal(R.NDA, [4,6]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI32_Subtract_ST;
var A, B, R: TTensorI32;
begin
  A := TNDAUt.AsArray<Integer>([6,8]);
  B := TNDAUt.AsArray<Integer>([2,4]);

  R := Integer(12) - B;

  CheckReal(R.NDA, [10,8]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI32_Multiply_TT;
var A, B, R: TTensorI32;
begin
  A := TNDAUt.AsArray<Integer>([6,8]);
  B := TNDAUt.AsArray<Integer>([2,4]);

  R := A * B;

  CheckReal(R.NDA, [12,32]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI32_Multiply_TS;
var A, B, R: TTensorI32;
begin
  A := TNDAUt.AsArray<Integer>([6,8]);
  B := TNDAUt.AsArray<Integer>([2,4]);

  R := A * Integer(2);

  CheckReal(R.NDA, [12,16]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI32_Multiply_ST;
var A, B, R: TTensorI32;
begin
  A := TNDAUt.AsArray<Integer>([6,8]);
  B := TNDAUt.AsArray<Integer>([2,4]);

  R := Integer(12) * B;

  CheckReal(R.NDA, [24,48]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI64_Add_TT;
var A, B, R: TTensorI64;
begin
  A := TNDAUt.AsArray<Int64>([6,8]);
  B := TNDAUt.AsArray<Int64>([2,4]);

  R := A + B;

  CheckReal(R.NDA, [8,12]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI64_Add_TS;
var A, B, R: TTensorI64;
begin
  A := TNDAUt.AsArray<Int64>([6,8]);
  B := TNDAUt.AsArray<Int64>([2,4]);

  R := A + Int64(2);

  CheckReal(R.NDA, [8,10]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI64_Add_ST;
var A, B, R: TTensorI64;
begin
  A := TNDAUt.AsArray<Int64>([6,8]);
  B := TNDAUt.AsArray<Int64>([2,4]);

  R := Int64(12) + B;

  CheckReal(R.NDA, [14,16]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI64_Subtract_TT;
var A, B, R: TTensorI64;
begin
  A := TNDAUt.AsArray<Int64>([6,8]);
  B := TNDAUt.AsArray<Int64>([2,4]);

  R := A - B;

  CheckReal(R.NDA, [4,4]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI64_Subtract_TS;
var A, B, R: TTensorI64;
begin
  A := TNDAUt.AsArray<Int64>([6,8]);
  B := TNDAUt.AsArray<Int64>([2,4]);

  R := A - Int64(2);

  CheckReal(R.NDA, [4,6]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI64_Subtract_ST;
var A, B, R: TTensorI64;
begin
  A := TNDAUt.AsArray<Int64>([6,8]);
  B := TNDAUt.AsArray<Int64>([2,4]);

  R := Int64(12) - B;

  CheckReal(R.NDA, [10,8]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI64_Multiply_TT;
var A, B, R: TTensorI64;
begin
  A := TNDAUt.AsArray<Int64>([6,8]);
  B := TNDAUt.AsArray<Int64>([2,4]);

  R := A * B;

  CheckReal(R.NDA, [12,32]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI64_Multiply_TS;
var A, B, R: TTensorI64;
begin
  A := TNDAUt.AsArray<Int64>([6,8]);
  B := TNDAUt.AsArray<Int64>([2,4]);

  R := A * Int64(2);

  CheckReal(R.NDA, [12,16]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.TTensorI64_Multiply_ST;
var A, B, R: TTensorI64;
begin
  A := TNDAUt.AsArray<Int64>([6,8]);
  B := TNDAUt.AsArray<Int64>([2,4]);

  R := Int64(12) * B;

  CheckReal(R.NDA, [24,48]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Add_TT;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := A + B;

  CheckReal(R.NDA, [8,12]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Add_TS;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := A + 2.0;

  CheckReal(R.NDA, [8,10]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Add_ST;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := 12.0 + B;

  CheckReal(R.NDA, [14,16]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Subtract_TT;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := A - B;

  CheckReal(R.NDA, [4,4]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Subtract_TS;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := A - 2.0;

  CheckReal(R.NDA, [4,6]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Subtract_ST;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := 12.0 - B;

  CheckReal(R.NDA, [10,8]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Multiply_TT;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := A * B;

  CheckReal(R.NDA, [12,32]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Multiply_TS;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := A * 2.0;

  CheckReal(R.NDA, [12,16]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Multiply_ST;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := 12.0 * B;

  CheckReal(R.NDA, [24,48]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Divide_TT;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := A / B;

  CheckReal(R.NDA, [3,2]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Divide_TS;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := A / 2.0;

  CheckReal(R.NDA, [3,4]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.TTensorF64_Divide_ST;
var A, B, R: TTensorF64;
begin
  A := TNDAUt.AsArray<Double>([6,8]);
  B := TNDAUt.AsArray<Double>([2,4]);

  R := 12.0 / B;

  CheckReal(R.NDA, [6,3]);
  CheckReal(A.NDA, [6,8]);
  CheckReal(B.NDA, [2,4]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.Complex_Add_TT;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := A + B;

  CheckComplex(R, [Cmplx128(2,2),Cmplx128(5,-1)]);
  CheckComplex(A, [Cmplx128(1,1),Cmplx128(2,-3)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
  CheckComplex(B, [Cmplx128(1,1),Cmplx128(3,2)]);
end;

procedure TTensorBackendTests.Complex_Add_TS;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := A + scalar;

  CheckComplex(R, [Cmplx128(2,2),Cmplx128(3,-2)]);
  CheckComplex(A, [Cmplx128(1,1),Cmplx128(2,-3)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.Complex_Add_ST;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := scalar + B;

  CheckComplex(R, [Cmplx128(2,2),Cmplx128(4,3)]);
  CheckComplex(B, [Cmplx128(1,1),Cmplx128(3,2)]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.Complex_Subtract_TT;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := A - B;

  CheckComplex(R, [Cmplx128(0,0),Cmplx128(-1,-5)]);
  CheckComplex(A, [Cmplx128(1,1),Cmplx128(2,-3)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
  CheckComplex(B, [Cmplx128(1,1),Cmplx128(3,2)]);
end;

procedure TTensorBackendTests.Complex_Subtract_TS;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := A - scalar;

  CheckComplex(R, [Cmplx128(0,0),Cmplx128(1,-4)]);
  CheckComplex(A, [Cmplx128(1,1),Cmplx128(2,-3)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.Complex_Subtract_ST;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := scalar - B;

  CheckComplex(R, [Cmplx128(0,0),Cmplx128(-2,-1)]);
  CheckComplex(B, [Cmplx128(1,1),Cmplx128(3,2)]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.Complex_Multiply_TT;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := A * B;

  CheckComplex(R, [Cmplx128(0,2),Cmplx128(12,-5)]);
  CheckComplex(A, [Cmplx128(1,1),Cmplx128(2,-3)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
  CheckComplex(B, [Cmplx128(1,1),Cmplx128(3,2)]);
end;

procedure TTensorBackendTests.Complex_Multiply_TS;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := A * scalar;

  CheckComplex(R, [Cmplx128(0,2),Cmplx128(5,-1)]);
  CheckComplex(A, [Cmplx128(1,1),Cmplx128(2,-3)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.Complex_Multiply_ST;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := scalar * B;

  CheckComplex(R, [Cmplx128(0,2),Cmplx128(1,5)]);
  CheckComplex(B, [Cmplx128(1,1),Cmplx128(3,2)]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.Complex_Divide_TT;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := A / B;

  CheckComplex(R, [Cmplx128(1,0),Cmplx128(0,-1)]);
  CheckComplex(A, [Cmplx128(1,1),Cmplx128(2,-3)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
  CheckComplex(B, [Cmplx128(1,1),Cmplx128(3,2)]);
end;

procedure TTensorBackendTests.Complex_Divide_TS;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := A / scalar;

  CheckComplex(R, [Cmplx128(1,0),Cmplx128(-0.5,-2.5)]);
  CheckComplex(A, [Cmplx128(1,1),Cmplx128(2,-3)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
end;

procedure TTensorBackendTests.Complex_Divide_ST;
var A, B, R: TTensorC128; scalar: TCmplx128;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(2,-3)]);
  B := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1),Cmplx128(3,2)]);
  scalar := Cmplx128(1,1);

  R := scalar / B;

  CheckComplex(R, [Cmplx128(1,0),Cmplx128(5/13,1/13)]);
  CheckComplex(B, [Cmplx128(1,1),Cmplx128(3,2)]);
  CheckTrue(R.NDA.Data <> B.NDA.Data);
end;

procedure TTensorBackendTests.MixedDouble_Add_TS;
var A, R: TTensorC128; scalar: Double;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(3,4), Cmplx128(-1,-1)]);
  scalar := 2;

  R := A + scalar;

  CheckComplex(R, [Cmplx128(5,4), Cmplx128(1,-1)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckComplex(A, [Cmplx128(3,4), Cmplx128(-1,-1)]);
end;

procedure TTensorBackendTests.MixedDouble_Add_ST;
var A, R: TTensorC128; scalar: Double;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(3,4), Cmplx128(-1,-1)]);
  scalar := 2;

  R := scalar + A;

  CheckComplex(R, [Cmplx128(5,4), Cmplx128(1,-1)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckComplex(A, [Cmplx128(3,4), Cmplx128(-1,-1)]);
end;

procedure TTensorBackendTests.MixedDouble_Subtract_TS;
var A, R: TTensorC128; scalar: Double;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(3,4), Cmplx128(-1,-1)]);
  scalar := 2;

  R := A - scalar;

  CheckComplex(R, [Cmplx128(1,4), Cmplx128(-3,-1)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckComplex(A, [Cmplx128(3,4), Cmplx128(-1,-1)]);
end;

procedure TTensorBackendTests.MixedDouble_Subtract_ST;
var A, R: TTensorC128; scalar: Double;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(3,4), Cmplx128(-1,-1)]);
  scalar := 2;

  R := scalar - A;

  CheckComplex(R, [Cmplx128(-1,-4), Cmplx128(3,1)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckComplex(A, [Cmplx128(3,4), Cmplx128(-1,-1)]);
end;

procedure TTensorBackendTests.MixedDouble_Multiply_TS;
var A, R: TTensorC128; scalar: Double;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(3,4), Cmplx128(-1,-1)]);
  scalar := 2;

  R := A * scalar;

  CheckComplex(R, [Cmplx128(6,8), Cmplx128(-2,-2)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckComplex(A, [Cmplx128(3,4), Cmplx128(-1,-1)]);
end;

procedure TTensorBackendTests.MixedDouble_Multiply_ST;
var A, R: TTensorC128; scalar: Double;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(3,4), Cmplx128(-1,-1)]);
  scalar := 2;

  R := scalar * A;

  CheckComplex(R, [Cmplx128(6,8), Cmplx128(-2,-2)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckComplex(A, [Cmplx128(3,4), Cmplx128(-1,-1)]);
end;

procedure TTensorBackendTests.MixedDouble_Divide_TS;
var A, R: TTensorC128; scalar: Double;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(3,4), Cmplx128(-1,-1)]);
  scalar := 2;

  R := A / scalar;

  CheckComplex(R, [Cmplx128(1.5,2), Cmplx128(-0.5,-0.5)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckComplex(A, [Cmplx128(3,4), Cmplx128(-1,-1)]);
end;

procedure TTensorBackendTests.MixedDouble_Divide_ST;
var A, R: TTensorC128; scalar: Double;
begin
  A := TNDAUt.AsArray<TCmplx128>([Cmplx128(3,4), Cmplx128(-1,-1)]);
  scalar := 2;

  R := scalar / A;

  CheckComplex(R, [Cmplx128(0.24,-0.32), Cmplx128(-1,1)]);
  CheckTrue(R.NDA.Data <> A.NDA.Data);
  CheckComplex(A, [Cmplx128(3,4), Cmplx128(-1,-1)]);
end;

procedure TTensorBackendTests.ConversionStrided;
var A: INDArray<Int64>; R: INDArray<TCmplx128>;
begin
  A := TNDAUt.AsArray<Int64>([1,2,3]);

  R := TNDAUt.AsType<TCmplx128>(A[[NDISpan(2,0,-1)]]);
  A := nil;

  CheckComplex(R, [Cmplx128(3,0), Cmplx128(2,0), Cmplx128(1,0)]);
end;

procedure TTensorBackendTests.ComplexDivisionStridedTS;
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
begin
  base := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1), Cmplx128(7,8), Cmplx128(2,-3)]);
  A := base[[NDISpan(2,0,-2)]];

  R := A / Cmplx128(1,1);

  CheckComplex(R, [Cmplx128(-0.5,-2.5), Cmplx128(1,0)]);
end;

procedure TTensorBackendTests.ComplexDivisionStridedST;
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
begin
  base := TNDAUt.AsArray<TCmplx128>([Cmplx128(1,1), Cmplx128(7,8), Cmplx128(2,-3)]);
  A := base[[NDISpan(2,0,-2)]];

  R := Cmplx128(1,1) / A;

  CheckComplex(R, [Cmplx128(-1/13,5/13), Cmplx128(1,0)]);
end;

procedure TTensorBackendTests.MixedDouble_Add_Views_TS;
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
    value, expected: TCmplx128;
    scalar: Double;
    I, J, layout: Integer;
begin
  scalar := 3;
  for layout := 0 to 2 do begin
    base := TNDAUt.AsArray<TCmplx128>([
      Cmplx128(1,2), Cmplx128(3,4), Cmplx128(5,6),
      Cmplx128(7,8), Cmplx128(9,10), Cmplx128(11,12)], [2,3]);
    case layout of
      0: A := base;
      1: A := base[[NDIAll, NDISpan(2,0,-1)]];
      2: A := base[[NDISpan(1,0,-1), NDISpan(2,0,-2)]];
    end;

    R := A + scalar;

    CheckTrue(CContiguousQ(R.NDA));
    CheckTrue(R.NDA.Data <> A.NDA.Data);
    for I := 0 to A.Shape[0] - 1 do
      for J := 0 to A.Shape[1] - 1 do begin
        value := A.NDA.GetItem([I,J]);
        expected := Cmplx128(value.Re + scalar, value.Im);
        CheckEquals(expected, R.NDA.GetItem([I,J]), 1e-12);
      end;
    for I := 0 to 1 do
      for J := 0 to 2 do
        CheckEquals(Cmplx128(1 + 6*I + 2*J, 2 + 6*I + 2*J),
          base.GetItem([I,J]), 0);
  end;
end;

procedure TTensorBackendTests.MixedDouble_Add_Views_ST;
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
    value, expected: TCmplx128;
    scalar: Double;
    I, J, layout: Integer;
begin
  scalar := 3;
  for layout := 0 to 2 do begin
    base := TNDAUt.AsArray<TCmplx128>([
      Cmplx128(1,2), Cmplx128(3,4), Cmplx128(5,6),
      Cmplx128(7,8), Cmplx128(9,10), Cmplx128(11,12)], [2,3]);
    case layout of
      0: A := base;
      1: A := base[[NDIAll, NDISpan(2,0,-1)]];
      2: A := base[[NDISpan(1,0,-1), NDISpan(2,0,-2)]];
    end;

    R := scalar + A;

    CheckTrue(CContiguousQ(R.NDA));
    CheckTrue(R.NDA.Data <> A.NDA.Data);
    for I := 0 to A.Shape[0] - 1 do
      for J := 0 to A.Shape[1] - 1 do begin
        value := A.NDA.GetItem([I,J]);
        expected := Cmplx128(value.Re + scalar, value.Im);
        CheckEquals(expected, R.NDA.GetItem([I,J]), 1e-12);
      end;
    for I := 0 to 1 do
      for J := 0 to 2 do
        CheckEquals(Cmplx128(1 + 6*I + 2*J, 2 + 6*I + 2*J),
          base.GetItem([I,J]), 0);
  end;
end;

procedure TTensorBackendTests.MixedDouble_Subtract_Views_TS;
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
    value, expected: TCmplx128;
    scalar: Double;
    I, J, layout: Integer;
begin
  scalar := 3;
  for layout := 0 to 2 do begin
    base := TNDAUt.AsArray<TCmplx128>([
      Cmplx128(1,2), Cmplx128(3,4), Cmplx128(5,6),
      Cmplx128(7,8), Cmplx128(9,10), Cmplx128(11,12)], [2,3]);
    case layout of
      0: A := base;
      1: A := base[[NDIAll, NDISpan(2,0,-1)]];
      2: A := base[[NDISpan(1,0,-1), NDISpan(2,0,-2)]];
    end;

    R := A - scalar;

    CheckTrue(CContiguousQ(R.NDA));
    CheckTrue(R.NDA.Data <> A.NDA.Data);
    for I := 0 to A.Shape[0] - 1 do
      for J := 0 to A.Shape[1] - 1 do begin
        value := A.NDA.GetItem([I,J]);
        expected := Cmplx128(value.Re - scalar, value.Im);
        CheckEquals(expected, R.NDA.GetItem([I,J]), 1e-12);
      end;
    for I := 0 to 1 do
      for J := 0 to 2 do
        CheckEquals(Cmplx128(1 + 6*I + 2*J, 2 + 6*I + 2*J),
          base.GetItem([I,J]), 0);
  end;
end;

procedure TTensorBackendTests.MixedDouble_Subtract_Views_ST;
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
    value, expected: TCmplx128;
    scalar: Double;
    I, J, layout: Integer;
begin
  scalar := 3;
  for layout := 0 to 2 do begin
    base := TNDAUt.AsArray<TCmplx128>([
      Cmplx128(1,2), Cmplx128(3,4), Cmplx128(5,6),
      Cmplx128(7,8), Cmplx128(9,10), Cmplx128(11,12)], [2,3]);
    case layout of
      0: A := base;
      1: A := base[[NDIAll, NDISpan(2,0,-1)]];
      2: A := base[[NDISpan(1,0,-1), NDISpan(2,0,-2)]];
    end;

    R := scalar - A;

    CheckTrue(CContiguousQ(R.NDA));
    CheckTrue(R.NDA.Data <> A.NDA.Data);
    for I := 0 to A.Shape[0] - 1 do
      for J := 0 to A.Shape[1] - 1 do begin
        value := A.NDA.GetItem([I,J]);
        expected := Cmplx128(scalar - value.Re, -value.Im);
        CheckEquals(expected, R.NDA.GetItem([I,J]), 1e-12);
      end;
    for I := 0 to 1 do
      for J := 0 to 2 do
        CheckEquals(Cmplx128(1 + 6*I + 2*J, 2 + 6*I + 2*J),
          base.GetItem([I,J]), 0);
  end;
end;

procedure TTensorBackendTests.MixedDouble_Multiply_Views_TS;
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
    value, expected: TCmplx128;
    scalar: Double;
    I, J, layout: Integer;
begin
  scalar := 3;
  for layout := 0 to 2 do begin
    base := TNDAUt.AsArray<TCmplx128>([
      Cmplx128(1,2), Cmplx128(3,4), Cmplx128(5,6),
      Cmplx128(7,8), Cmplx128(9,10), Cmplx128(11,12)], [2,3]);
    case layout of
      0: A := base;
      1: A := base[[NDIAll, NDISpan(2,0,-1)]];
      2: A := base[[NDISpan(1,0,-1), NDISpan(2,0,-2)]];
    end;

    R := A * scalar;

    CheckTrue(CContiguousQ(R.NDA));
    CheckTrue(R.NDA.Data <> A.NDA.Data);
    for I := 0 to A.Shape[0] - 1 do
      for J := 0 to A.Shape[1] - 1 do begin
        value := A.NDA.GetItem([I,J]);
        expected := scalar * value;
        CheckEquals(expected, R.NDA.GetItem([I,J]), 1e-12);
      end;
    for I := 0 to 1 do
      for J := 0 to 2 do
        CheckEquals(Cmplx128(1 + 6*I + 2*J, 2 + 6*I + 2*J),
          base.GetItem([I,J]), 0);
  end;
end;

procedure TTensorBackendTests.MixedDouble_Multiply_Views_ST;
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
    value, expected: TCmplx128;
    scalar: Double;
    I, J, layout: Integer;
begin
  scalar := 3;
  for layout := 0 to 2 do begin
    base := TNDAUt.AsArray<TCmplx128>([
      Cmplx128(1,2), Cmplx128(3,4), Cmplx128(5,6),
      Cmplx128(7,8), Cmplx128(9,10), Cmplx128(11,12)], [2,3]);
    case layout of
      0: A := base;
      1: A := base[[NDIAll, NDISpan(2,0,-1)]];
      2: A := base[[NDISpan(1,0,-1), NDISpan(2,0,-2)]];
    end;

    R := scalar * A;

    CheckTrue(CContiguousQ(R.NDA));
    CheckTrue(R.NDA.Data <> A.NDA.Data);
    for I := 0 to A.Shape[0] - 1 do
      for J := 0 to A.Shape[1] - 1 do begin
        value := A.NDA.GetItem([I,J]);
        expected := scalar * value;
        CheckEquals(expected, R.NDA.GetItem([I,J]), 1e-12);
      end;
    for I := 0 to 1 do
      for J := 0 to 2 do
        CheckEquals(Cmplx128(1 + 6*I + 2*J, 2 + 6*I + 2*J),
          base.GetItem([I,J]), 0);
  end;
end;

procedure TTensorBackendTests.MixedDouble_Divide_Views_TS;
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
    value, expected: TCmplx128;
    scalar: Double;
    I, J, layout: Integer;
begin
  scalar := 3;
  for layout := 0 to 2 do begin
    base := TNDAUt.AsArray<TCmplx128>([
      Cmplx128(1,2), Cmplx128(3,4), Cmplx128(5,6),
      Cmplx128(7,8), Cmplx128(9,10), Cmplx128(11,12)], [2,3]);
    case layout of
      0: A := base;
      1: A := base[[NDIAll, NDISpan(2,0,-1)]];
      2: A := base[[NDISpan(1,0,-1), NDISpan(2,0,-2)]];
    end;

    R := A / scalar;

    CheckTrue(CContiguousQ(R.NDA));
    CheckTrue(R.NDA.Data <> A.NDA.Data);
    for I := 0 to A.Shape[0] - 1 do
      for J := 0 to A.Shape[1] - 1 do begin
        value := A.NDA.GetItem([I,J]);
        expected := value / scalar;
        CheckEquals(expected, R.NDA.GetItem([I,J]), 1e-12);
      end;
    for I := 0 to 1 do
      for J := 0 to 2 do
        CheckEquals(Cmplx128(1 + 6*I + 2*J, 2 + 6*I + 2*J),
          base.GetItem([I,J]), 0);
  end;
end;

procedure TTensorBackendTests.MixedDouble_Divide_Views_ST;
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
    value, expected: TCmplx128;
    scalar: Double;
    I, J, layout: Integer;
begin
  scalar := 3;
  for layout := 0 to 2 do begin
    base := TNDAUt.AsArray<TCmplx128>([
      Cmplx128(1,2), Cmplx128(3,4), Cmplx128(5,6),
      Cmplx128(7,8), Cmplx128(9,10), Cmplx128(11,12)], [2,3]);
    case layout of
      0: A := base;
      1: A := base[[NDIAll, NDISpan(2,0,-1)]];
      2: A := base[[NDISpan(1,0,-1), NDISpan(2,0,-2)]];
    end;

    R := scalar / A;

    CheckTrue(CContiguousQ(R.NDA));
    CheckTrue(R.NDA.Data <> A.NDA.Data);
    for I := 0 to A.Shape[0] - 1 do
      for J := 0 to A.Shape[1] - 1 do begin
        value := A.NDA.GetItem([I,J]);
        expected := Cmplx128(scalar, 0) / value;
        CheckEquals(expected, R.NDA.GetItem([I,J]), 1e-12);
      end;
    for I := 0 to 1 do
      for J := 0 to 2 do
        CheckEquals(Cmplx128(1 + 6*I + 2*J, 2 + 6*I + 2*J),
          base.GetItem([I,J]), 0);
  end;
end;

initialization

  RegisterTest(TTensorBackendTests.Suite);

end.
