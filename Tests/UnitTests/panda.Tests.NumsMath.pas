unit panda.Tests.NumsMath;

interface

uses
    Math
  , SysUtils
  , panda.Intfs
  , panda.Nums
  , panda.NumsMath
  , panda.NumsQP
  , panda.NumsMathQ
  , panda.Tests.NDATestCase
  ;

type
  TNumsMathTests = class(TNDATestCase)
  private
    procedure CheckComponent(aExpected, aActual: Double);
    procedure CheckSinCos(aImaginary: Double);
  protected const
    dTol = 1e-14;
  published
    procedure AddedFunctionReferences;
    procedure ReciprocalTrigExtremes;
    procedure HyperbolicTinyAndLarge;
    procedure InverseRealCuts;
    procedure InverseTinyAndExtreme;
    procedure SinSmallArg_F64;
    procedure Sin_7PiDiv6;
    procedure SinCosNearRealAxis;
    procedure SinCosHyperbolicBranches;
    procedure TanComplex;
    procedure CotComplex;
    procedure TanNearPole;
    procedure CotNearPole;
    procedure TanTiny;
    procedure CotTiny;
    procedure TanLargeImaginary;
    procedure CotLargeImaginary;
    procedure TanCotThreshold;
    procedure TanCotRealAxis;
  end;

implementation

uses
    panda.NumsAP
  , panda.NumsMathAP
  ;

// Independent machine references: Python cmath at exact binary inputs.
procedure TNumsMathTests.AddedFunctionReferences;
var z, value: TCmplx128;
begin
  z.Init(0.5, 0.25);

  value := dcCsc(z);

  CheckComponent(1.6838612682157232, value.Re);
  CheckComponent(-0.75490970140504443, value.Im);

  value := dcSec(z);

  CheckComponent(1.0853586047516139, value.Re);
  CheckComponent(0.14522062866143562, value.Im);

  value := dcSinh(z);

  CheckComponent(0.50489571438799496, value.Re);
  CheckComponent(0.27897912835026151, value.Im);

  value := dcCosh(z);

  CheckComponent(1.0925708047319176, value.Re);
  CheckComponent(0.12892104172809826, value.Im);

  value := dcTanh(z);

  CheckComponent(0.4854872810241353, value.Re);
  CheckComponent(0.19805544995134958, value.Im);

  value := dcArcSin(z);

  CheckComponent(0.50160885327550075, value.Re);
  CheckComponent(0.28139605624529274, value.Im);

  value := dcArcCos(z);

  CheckComponent(1.069187473519396, value.Re);
  CheckComponent(-0.28139605624529274, value.Im);

  value := dcArcTan(z);

  CheckComponent(0.4842544903299662, value.Re);
  CheckComponent(0.20058661813123432, value.Im);

  value := dcArcCot(z);

  CheckComponent(1.0865418364649304, value.Re);
  CheckComponent(-0.2005866181312343, value.Im);

  value := dcArcCsc(z);

  CheckComponent(1.0355579114000761, value.Re);
  CheckComponent(-1.232161535170996, value.Im);

  value := dcArcSec(z);

  CheckComponent(0.53523841539482064, value.Re);
  CheckComponent(1.232161535170996, value.Im);
end;

procedure TNumsMathTests.ReciprocalTrigExtremes;
var z, value: TCmplx128;
    scale: Double;
begin
  z.Init(1E-200, 1E-200);

  value := dcCsc(z);

  CheckComponent(5E199, value.Re);
  CheckComponent(-5E199, value.Im);

  z.Init(1, 700);
  scale := 2 * Exp(-700.0);

  value := dcCsc(z);

  CheckComponent(scale * Sin(1), value.Re);
  CheckComponent(-scale * Cos(1), value.Im);

  value := dcSec(z);

  CheckComponent(scale * Cos(1), value.Re);
  CheckComponent(scale * Sin(1), value.Im);

  z.Init(1, 1000);

  value := dcCsc(z);

  CheckComponent(0, value.Re);
  CheckComponent(0, value.Im);
end;

procedure TNumsMathTests.HyperbolicTinyAndLarge;
var z, value: TCmplx128;
begin
  CheckComponent(1E-100, dSinh(1E-100));

  z.Init(1E-100, 2E-100);

  value := dcSinh(z);

  CheckComponent(1E-100, value.Re);
  CheckComponent(2E-100, value.Im);

  value := dcCosh(z);

  CheckComponent(1, value.Re);
  CheckComponent(2E-200, value.Im);

  z.Init(1000, 0.5);

  value := dcTanh(z);

  CheckComponent(1, value.Re);
  CheckComponent(0, value.Im);

  CheckComponent(1.1169973830808555E308, dSinh(710));

  CheckComponent(1.1169973830808555E308, dCosh(710));
end;

procedure TNumsMathTests.InverseRealCuts;
var z, value: TCmplx128;
begin
  z.Init(2, 0);

  value := dcArcSin(z);

  CheckComponent(Pi/2, value.Re);
  CheckComponent(-1.3169578969248167086, value.Im);

  value := dcArcCos(z);

  CheckComponent(0, value.Re);
  CheckComponent(1.3169578969248167086, value.Im);

  z.Init(-2, 0);

  value := dcArcCos(z);

  CheckComponent(Pi, value.Re);
  CheckComponent(-1.3169578969248167086, value.Im);

  z.Init(0, -2);

  value := dcArcTan(z);

  CheckComponent(Pi/2, value.Re);
  CheckComponent(-0.5493061443340548457, value.Im);

  z.Init(0, 0);

  value := dcArcCot(z);

  CheckComponent(Pi/2, value.Re);
  CheckComponent(0, value.Im);
end;

procedure TNumsMathTests.InverseTinyAndExtreme;
var z, value: TCmplx128;
begin
  z.Init(1E-100, 2E-100);

  value := dcArcSin(z);

  CheckComponent(1E-100, value.Re);
  CheckComponent(2E-100, value.Im);

  z.Init(2, 1E-100);

  value := dcArcCos(z);

  CheckComponent(1E-100/Sqrt(3), value.Re);
  CheckComponent(-1.3169578969248167086, value.Im);

  z.Init(1, 1E-100);

  value := dcArcCos(z);

  CheckComponent(1E-50, value.Re);
  CheckComponent(-1E-50, value.Im);

  z.Init(1E200, 1E200);

  value := dcArcSin(z);

  CheckComponent(Pi/4, value.Re);
  CheckComponent(461.55673936964905, value.Im);

  z.Init(1E-200, 1);

  value := dcArcTan(z);

  CheckComponent(Pi/4, value.Re);
  CheckComponent(230.60508288968455, value.Im);
end;

procedure TNumsMathTests.CheckSinCos(aImaginary: Double);
var argument, value: TCmplx128;
    bigArgument, expected: TCmplx;
    I: Integer;
begin
  argument.Init(0.25, aImaginary);
  bigArgument.Re.Init(argument.Re, 200);
  bigArgument.Im.Init(argument.Im, 200);
  I := 0;
  while I < 2 do begin
    if I = 0 then begin
      value := dcSin(argument);
      expected := CmplxSin(bigArgument);
    end else begin
      value := dcCos(argument);
      expected := CmplxCos(bigArgument);
    end;

    CheckEquals(1.0, value.Re / expected.Re.AsDouble, 8E-15);
    if aImaginary = 0 then
      CheckEquals(0.0, value.Im, 0)
    else
      CheckEquals(1.0, value.Im / expected.Im.AsDouble, 8E-15);
    Inc(I);
  end;
end;

procedure TNumsMathTests.SinCosNearRealAxis;
begin
  CheckSinCos(0);

  CheckSinCos(1E-14);

  CheckSinCos(-1E-14);

  CheckSinCos(1E-100);

  CheckSinCos(-1E-100);
end;

procedure TNumsMathTests.SinCosHyperbolicBranches;
begin
  CheckSinCos(0.499999999);

  CheckSinCos(0.5);

  CheckSinCos(-0.5);

  CheckSinCos(0.500000001);

  CheckSinCos(20);

  CheckSinCos(-20);

  CheckSinCos(700);
end;


procedure TNumsMathTests.SinSmallArg_F64;
var I: Integer;
begin
  for I := 5 to 10 do
    CheckEquals(System.Sin(Pi/I), dSin(Pi/I), dTol);
end;

procedure TNumsMathTests.Sin_7PiDiv6;
var x, dx, s, s2: Double;
begin
  x := 7*Pi/6;
  s := Sin(x);

  dx := Double(x - cPiF128);
  s2 := -dSin(dx);

  CheckComponent(-0.5, s);
  CheckComponent(-0.5, s2);
end;

// References: Wolfram Engine 14.3, N[f[SetPrecision[x,Infinity] +
// I SetPrecision[y,Infinity]],80]. Components are checked independently.
procedure TNumsMathTests.CheckComponent(aExpected, aActual: Double);
begin
  Check(not IsNan(aActual) and not IsInfinite(aActual));
  if aExpected = 0 then
    CheckEquals(0.0, aActual, 0)
  else
    CheckEquals(1.0, aActual / aExpected, 3E-14);
end;

procedure TNumsMathTests.TanComplex;
var z, value: TCmplx128;
begin
  z.Init(1.25, 0.5);

  value := dcTan(z);

  CheckComponent(0.8066346988510736201, value.Re);
  CheckComponent(1.5839635482844239862, value.Im);
end;

procedure TNumsMathTests.CotComplex;
var z, value: TCmplx128;
begin
  z.Init(1.25, 0.5);

  value := dcCot(z);

  CheckComponent(0.2552964563912747952, value.Re);
  CheckComponent(-0.5013177359044193216, value.Im);
end;

procedure TNumsMathTests.TanNearPole;
var z, value: TCmplx128;
begin
  z.Init(1.5707963267948966, 1E-20);

  value := dcTan(z);

  CheckComponent(1.6331238917625911062E16, value.Re);
  CheckComponent(2.6670937169796801960E12, value.Im);

  z.Im := 1;

  value := dcTan(z);

  CheckComponent(4.4335989774385407289E-17, value.Re);
  CheckComponent(1.3130352854993313036, value.Im);
end;

procedure TNumsMathTests.CotNearPole;
var z, value: TCmplx128;
begin
  z.Init(1E-10, 1E-20);

  value := dcCot(z);

  CheckComponent(9.9999999999999996355E9, value.Re);
  CheckComponent(-0.9999999999999998723, value.Im);

  z.Init(1.5707963267948966, 1E-20);

  value := dcCot(z);

  CheckComponent(6.123233995736766E-17, value.Re);
  CheckComponent(-1E-20, value.Im);

  z.Init(3.141592653589793, 1);

  value := dcCot(z);

  CheckComponent(-8.8671979548770814578E-17, value.Re);
  CheckComponent(-1.3130352854993313036, value.Im);
end;

procedure TNumsMathTests.TanTiny;
var z, value: TCmplx128;
begin
  z.Init(1E-300, -1E-300);

  value := dcTan(z);

  CheckComponent(1E-300, value.Re);
  CheckComponent(-1E-300, value.Im);
end;

procedure TNumsMathTests.CotTiny;
var z, value: TCmplx128;
begin
  z.Init(1E-300, -1E-300);

  value := dcCot(z);

  CheckComponent(5E299, value.Re);
  CheckComponent(5E299, value.Im);
end;

procedure TNumsMathTests.TanLargeImaginary;
var z, value: TCmplx128;
begin
  z.Init(1.25, 10);

  value := dcTan(z);

  CheckComponent(2.4670860636445810937E-9, value.Re);
  CheckComponent(1.000000003302560133, value.Im);

  z.Init(1.25, 1000);

  value := dcTan(z);

  CheckComponent(0, value.Re);
  CheckComponent(1, value.Im);

  z.Init(1.25, -1E308);

  value := dcTan(z);

  CheckComponent(0, value.Re);
  CheckComponent(-1, value.Im);
end;

procedure TNumsMathTests.CotLargeImaginary;
var z, value: TCmplx128;
begin
  z.Init(1.25, 10);

  value := dcCot(z);

  CheckComponent(2.4670860473491810026E-9, value.Re);
  CheckComponent(-0.9999999966974398719, value.Im);

  z.Init(1.25, -1000);

  value := dcCot(z);

  CheckComponent(0, value.Re);
  CheckComponent(1, value.Im);

  z.Init(1.25, 1E308);

  value := dcCot(z);

  CheckComponent(0, value.Re);
  CheckComponent(-1, value.Im);
end;

procedure TNumsMathTests.TanCotThreshold;
const ys: array[0..2] of Double = (0.49999999999999994, 0.5, 0.5000000000000001);
var z, value: TCmplx128;
    index: Integer;
begin
  index := 0;
  while index < Length(ys) do begin
    z.Init(1.25, ys[index]);

    value := dcTan(z);

    CheckComponent(0.8066346988510736201, value.Re);
    CheckComponent(1.5839635482844239862, value.Im);

    z.Im := -ys[index];

    value := dcCot(z);

    CheckComponent(0.2552964563912747952, value.Re);
    CheckComponent(0.5013177359044193216, value.Im);
    Inc(index);
  end;
end;

procedure TNumsMathTests.TanCotRealAxis;
var z, value: TCmplx128;
begin
  z.Init(1.25, 0);

  value := dcTan(z);

  CheckComponent(3.0095696738628312882, value.Re);
  CheckComponent(0, value.Im);

  value := dcCot(z);

  CheckComponent(0.3322734172545285677, value.Re);
  CheckComponent(0, value.Im);

  z.Init(0, 0);

  value := dcTan(z);

  CheckComponent(0, value.Re);
  CheckComponent(0, value.Im);
end;

initialization

  RegisterTest(TNumsMathTests.Suite);

end.
