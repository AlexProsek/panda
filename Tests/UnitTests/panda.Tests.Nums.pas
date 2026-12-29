unit panda.Tests.Nums;

interface

uses
    SysUtils
  , Math
  , panda.Tests.NDATestCase
  , panda.Nums
  ;

type
  TCmplxTests = class(TNDATestCase)
  const
    cTol = 1e-8;
  published
    procedure InitAliasedCmplx64;
    procedure InitAliasedCmplx128;
    procedure AddCmplx64;
    procedure NegCmplx64;
    procedure MulCmplx64;
    procedure DivCmplx64;

    procedure DivCmplx128;
  end;

  TNumUtilsTests = class(TNDATestCase)
  published
    procedure IsFiniteF32;
    procedure IsFiniteF64;
    procedure IsFiniteC128;
  end;

implementation

{$region 'TCmplxTests'}

procedure TCmplxTests.InitAliasedCmplx64;
var a: TCmplx64;
begin
  a.Init(2, 3);

  a.Init(-a.Im, a.Re);

  CheckEquals(-3, a.Re, 0);
  CheckEquals(2, a.Im, 0);
end;

procedure TCmplxTests.InitAliasedCmplx128;
var a: TCmplx128;
begin
  a.Init(2, 3);

  a.Init(-a.Im, a.Re);

  CheckEquals(-3, a.Re, 0);
  CheckEquals(2, a.Im, 0);
end;

procedure TCmplxTests.AddCmplx64;
var a, b, c: TCmplx64;
begin
  a.Init(1, 2);
  b.Init(3, 4);
  c := a + b;

  CheckEquals(4, c.Re);
  CheckEquals(6, c.Im);
end;

procedure TCmplxTests.NegCmplx64;
var a: TCmplx64;
begin
  a.Init(1, 2);
  a := -a;
  CheckEquals(-1, a.Re);
  CheckEquals(-2, a.Im);

  a := -a;
  CheckEquals(1, a.Re);
  CheckEquals(2, a.Im);
end;

procedure TCmplxTests.MulCmplx64;
var a, b, c: TCmplx64;
begin
  a.Init(1, 2);
  b.Init(3, 4);
  c := a * b;

  CheckEquals(-5, c.Re);
  CheckEquals(10, c.Im);
end;

procedure TCmplxTests.DivCmplx64;
var a, b, c: TCmplx64;
begin
  a.Init(1, 2);
  b.Init(3, 4);
  c := a / b;

  CheckEquals(0.44, c.Re, cEpsF32);
  CheckEquals(0.08, c.Im, cEpsF32);
end;

procedure TCmplxTests.DivCmplx128;
var a, b, c: TCmplx128;
begin
  a.Init(1, 2);
  b.Init(3, 4);
  c := a / b;

  CheckEquals(0.44, c.Re, cEpsF64);
  CheckEquals(0.08, c.Im, cEpsF64);
end;

{$endregion}

{$region 'TNumUtilsTests'}

procedure TNumUtilsTests.IsFiniteF32;
var a: Single;
begin
  a := 1;
  CheckTrue(IsFinite(a));

  a := Infinity;
  CheckFalse(IsFinite(a));

  a := NaN;
  CheckFalse(IsFinite(a));
end;

procedure TNumUtilsTests.IsFiniteF64;
var a: Double;
begin
  a := 1;
  CheckTrue(IsFinite(a));

  a := Infinity;
  CheckFalse(IsFinite(a));

  a := NaN;
  CheckFalse(IsFinite(a));
end;

procedure TNumUtilsTests.IsFiniteC128;
var a: TCmplx128;
begin
  a.Init(1, -2);
  CheckTrue(IsFinite(a));

  a.Init(Infinity, 0);
  CheckFalse(IsFinite(a));

  a.Init(NaN, -3);
  CheckFalse(IsFinite(a));

  a.Init(3, Infinity);
  CheckFalse(IsFinite(a));

  a.Init(0, NaN);
  CheckFalse(IsFinite(a));
end;

{$endregion}

initialization

  RegisterTest(TCmplxTests.Suite);
  RegisterTest(TNumUtilsTests.Suite);

end.
