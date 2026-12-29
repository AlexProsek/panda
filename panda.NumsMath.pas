unit panda.NumsMath;

interface

uses
    panda.Nums
  , Math
  ;

{$I AsmDefs.inc}

function dSin(const aX: Double): Double; inline;
/// <summary>Machine hyperbolic sine, retaining tiny inputs.</summary>
function dSinh(const aX: Double): Double;
/// <summary>Machine hyperbolic cosine, avoiding intermediate exponential overflow.</summary>
function dCosh(const aX: Double): Double;

function dcExp(const aX: TCmplx128): TCmplx128; inline;
/// <summary>
///   Logarithm of complex number
/// </summary>
/// <param name = 'aX'>Complex Number </param>
/// <remarks> Error with use ln(0,0i) </remarks>
function dcLn(const aX: TCmplx128): TCmplx128; inline;
function dcLog2(const aX: TCmplx128): TCmplx128; inline;
function dcLog10(const aX: TCmplx128): TCmplx128; inline;

function dcPower(const base, exponent: TCmplx128): TCmplx128; inline;
function dcSqrt(const aX: TCmplx128): TCmplx128; inline;
// dcSqrt2 uses algebraic formula
function dcSqrt2(const aX: TCmplx128): TCmplx128;
function dcSquare(const aX: TCmplx128): TCmplx128; inline;
function dcReciprocal(const aX: TCmplx128): TCmplx128; inline;

/// <summary>Complex sine with machine components, preserving small imaginary parts.</summary>
function dcSin(const aX: TCmplx128): TCmplx128; inline;
/// <summary>Complex cosine with machine components, preserving small imaginary parts.</summary>
function dcCos(const aX: TCmplx128): TCmplx128; inline;
/// <summary>Complex tangent, with scaled evaluation near poles and for large imaginary parts.</summary>
function dcTan(const aX: TCmplx128): TCmplx128;

/// <summary>Reciprocal sine, scaled for tiny inputs and large imaginary parts.</summary>
function dcCsc(const aX: TCmplx128): TCmplx128;
/// <summary>Reciprocal cosine, scaled for tiny denominators and large imaginary parts.</summary>
function dcSec(const aX: TCmplx128): TCmplx128;
/// <summary>Complex cotangent, evaluated directly near poles; zero retains floating-point division errors.</summary>
function dcCot(const aX: TCmplx128): TCmplx128;

/// <summary>Complex hyperbolic sine, retaining tiny components.</summary>
function dcSinh(const aX: TCmplx128): TCmplx128;
/// <summary>Complex hyperbolic cosine, evaluated without exponential subtraction.</summary>
function dcCosh(const aX: TCmplx128): TCmplx128;
/// <summary>Complex hyperbolic tangent, scaled near poles and for large real parts.</summary>
function dcTanh(const aX: TCmplx128): TCmplx128;
function dcCoth(const aX: TCmplx128): TCmplx128;

function dcSech(const aX: TCmplx128): TCmplx128;
function dcCsch(const aX: TCmplx128): TCmplx128;

// Principal inverses in radians. On the real cuts, ArcSin's imaginary sign
// is opposite to the real input; ArcCos = Pi/2 - ArcSin. Signed zeros do not
// select a side of a cut. ArcTan has real part Pi/2 on its imaginary cuts.
function dcArcSin(const aX: TCmplx128): TCmplx128;
function dcArcCos(const aX: TCmplx128): TCmplx128;
function dcArcTan(const aX: TCmplx128): TCmplx128;

function dcArcCsc(const aX: TCmplx128): TCmplx128;
function dcArcSec(const aX: TCmplx128): TCmplx128;
// ArcCot(z) = ArcTan(1/z), with ArcCot(0) = Pi/2.
function dcArcCot(const aX: TCmplx128): TCmplx128;

function dcIsClose(const A, B: TCmplx128; const aTol, rTol: Double): Boolean;

{$region 'low-level functions'}

const
  cLn2: Double  = 0.693147180559945309;
  cLn10: Double = 2.3025850929940456840;
  I: TCmplx128 = (Re: 0.0; Im: 1.0);

{$endregion}

implementation

function dSin(const aX: Double): Double;
begin
  Result := System.Sin(aX);
end;

function dcIsClose(const A, B: TCmplx128; const aTol, rTol: Double): Boolean;
begin
  Result := ((A - B).Abs) <= (aTol + rTol * Max(A.Abs, B.Abs));
end;

function dcExp(const aX: TCmplx128): TCmplx128;
var r, c, s: Double;
begin
  r := Exp(aX.Re);
  SinCos(aX.Im, s, c);
  Result.Re := r * c;
  Result.Im := r * s;
end;

function dcLn(const aX: TCmplx128): TCmplx128;
begin
  Result.Re := Math.LogN(Exp(1), aX.Abs);
  Result.Im := aX.Arg;
end;

function dcLog2(const aX: TCmplx128): TCmplx128;
begin
  Result := dcLn(aX);
  with Result do begin
    Re := Re / cLn2;
    Im := Im / cLn2;
  end;
end;

function dcLog10(const aX: TCmplx128): TCmplx128;
begin
  Result := dcLn(aX);
  with Result do begin
    Re := Re / cLn10;
    Im := Im / cLn10;
  end;
end;

function dcPower(const base, exponent: TCmplx128): TCmplx128;
begin
  Result := dcExp(exponent * dcLn(base));
end;

function dcSqrt(const aX: TCmplx128): TCmplx128; inline;
var r, c, s: Double;
begin
  r := Sqrt(aX.Abs);
  SinCos(aX.Arg/2, s, c);
  Result.Re := r * c;
  Result.Im := r * s;
end;

function dcSqrt2(const aX: TCmplx128): TCmplx128;
var r: Double;
begin
  r := aX.Abs;
  Result.Re := Sqrt((r + aX.Re) / 2);
  if aX.Im >= 0 then
    Result.Im := Sqrt((r - aX.Re) / 2)
  else
    Result.Im := -Sqrt((r - aX.Re) / 2);
end;

function dcSquare(const aX: TCmplx128): TCmplx128;
begin
  with aX do begin
    Result.Re := Re * Re - Im * Im;
    Result.Im := 2 * Re * Im;
  end;
end;

function dcReciprocal(const aX: TCmplx128): TCmplx128;
var tmp: Double;
begin
  with aX do begin
    tmp := Re * Re + Im * Im;
    Result.Re := Re / tmp;
    Result.Im := -Im / tmp;
  end;
end;

// Share stable hyperbolic factors between complex sine and cosine.
procedure dSinhCosh(aX: Double; out aSinh, aCosh: Double); inline;
var magnitude, t, reciprocal: Double;
{$ifdef FPC}
    term, next: Double;
    divisor: Integer;
{$endif}
begin
  magnitude := Abs(aX);
  if magnitude < 0.5 then begin
    // Sinh in the RTL rounds small arguments to zero. ExpMinus1 also avoids
    // the cancellation in Exp(y) - Exp(-y) near the real axis.
{$ifdef FPC}
    t := magnitude;
    term := magnitude;
    divisor := 2;
    while True do begin
      term := term * (magnitude / divisor);
      next := t + term;
      if next = t then Break;
      t := next;
      Inc(divisor);
    end;
{$else}
    t := ExpMinus1(magnitude);
{$endif}
    reciprocal := 1 / (1 + t);
    aSinh := 0.5 * (t + t * reciprocal);
    aCosh := 1 + 0.5 * t * t * reciprocal;
  end else
  if magnitude > 700 then begin
    t := Exp(magnitude * 0.5);
    t := (0.5 * t) * t;
    reciprocal := 0.25 / t;
    aSinh := t - reciprocal;
    aCosh := t + reciprocal;
  end else begin
    t := Exp(magnitude);
    reciprocal := 1 / t;
    aSinh := 0.5 * (t - reciprocal);
    aCosh := 0.5 * (t + reciprocal);
  end;
  if aX < 0 then
    aSinh := -aSinh;
end;

function dSinh(const aX: Double): Double;
var cosine: Double;
begin
  dSinhCosh(aX, Result, cosine);
end;

function dCosh(const aX: Double): Double;
var sine: Double;
begin
  dSinhCosh(aX, sine, Result);
end;

// Scaling is needed only outside the ordinary range. In particular squaring a
// tiny reciprocal-trig denominator must not turn a finite result into a pole.
function ScaledReciprocal(const aX: TCmplx128): TCmplx128; inline;
var scale, re, im, denominator: Double;
begin
  scale := Max(Abs(aX.Re), Abs(aX.Im));
  if (scale >= 1E-150) and (scale <= 1E150) then
    exit(aX.Reciprocal);
  re := aX.Re / scale;
  im := aX.Im / scale;
  denominator := re * re + im * im;
  Result.Re := (re / denominator) / scale;
  Result.Im := (-im / denominator) / scale;
end;

function dcSin(const aX: TCmplx128): TCmplx128;
var sine, cosine, hyperbolicSine, hyperbolicCosine: Double;
begin
  SinCos(aX.Re, sine, cosine);
  dSinhCosh(aX.Im, hyperbolicSine, hyperbolicCosine);
  Result.Re := sine * hyperbolicCosine;
  Result.Im := cosine * hyperbolicSine;
end;

function dcCos(const aX: TCmplx128): TCmplx128;
var sine, cosine, hyperbolicSine, hyperbolicCosine: Double;
begin
  SinCos(aX.Re, sine, cosine);
  dSinhCosh(aX.Im, hyperbolicSine, hyperbolicCosine);
  Result.Re := cosine * hyperbolicCosine;
  Result.Im := -sine * hyperbolicSine;
end;

// These routines stay out of line so their workspace does not inflate mixed-type
// evaluators and slow unrelated real-valued branches.
// Both functions use a sum of squares near the real axis and exponentially
// scaled formulas away from it. Cotangent is evaluated directly near its poles.
function dcTan(const aX: TCmplx128): TCmplx128;
{$if defined(CPUX86) or defined(FPC)}
const
  cPiHalfHi = Double(1.57079632673412561417);
  cPiHalfMid = Double(6.07710050630396597660E-11);
  cPiHalfLo = Double(2.02226624879595063154E-21);
{$endif}
var s, c, a, b, t, q, d, scale, u, v: Double;
{$if defined(CPUX86) or defined(FPC)}
    quadrant: Integer;
{$endif}
begin
  SinCos(aX.Re, s, c);
{$if defined(CPUX86) or defined(FPC)}
  // Correct x87 argument reduction near zeros of either component. The split
  // products are exact for these moderate arguments; tiny residuals survive.
  if (Min(Abs(s), Abs(c)) < 1E-8) and (Abs(aX.Re) < 1E5) then begin
    quadrant := Round(aX.Re / (Pi / 2));
    q := aX.Re - quadrant * cPiHalfHi;
    q := q - quadrant * cPiHalfMid;
    q := q - quadrant * cPiHalfLo;
    case quadrant and 3 of
      0: begin s := Sin(q); c := Cos(q); end;
      1: begin s := Cos(q); c := -Sin(q); end;
      2: begin s := -Sin(q); c := -Cos(q); end;
      3: begin s := -Cos(q); c := Sin(q); end;
    end;
  end;
{$endif}
  a := c;
  b := s;
  if Abs(aX.Im) <= 0.5 then begin
    // Tanh retains tiny arguments, unlike a difference of exponentials.
    t := {$ifdef FPC}dSinh(aX.Im) / dCosh(aX.Im){$else}Tanh(aX.Im){$endif};
    u := b * t;
    scale := Max(Abs(a), Abs(u));
    if scale < 1E-150 then begin
      // Avoid underflow when squaring a tiny cotangent denominator.
      u := u / scale;
      v := a / scale;
      d := v * v + u * u;
      Result.Re := ((b * v * (1 - t * t)) / d) / scale;
      Result.Im := ((t / scale) / d) / scale;
    end else begin
      d := a * a + u * u;
      Result.Re := (a * b * (1 - t * t)) / d;
      Result.Im := t / d;
    end;
  end else begin
    // Exp(-Abs(y)) squared avoids overflowing 2*Abs(y) for large finite y.
    q := Exp(-Abs(aX.Im));
    q := q * q;
    t := 1 - q;
    d := t * t + 4 * q * a * a;
    Result.Re := (4 * q * s * c) / d;
    Result.Im := (1 - q * q) / d;
    if aX.Im < 0 then Result.Im := -Result.Im;
  end;
end;

function dcCsc(const aX: TCmplx128): TCmplx128;
var s, c, q, scale: Double;
    z: TCmplx128;
begin
  if Abs(aX.Im) <= 350 then
    exit(ScaledReciprocal(dcSin(aX)));
  SinCos(aX.Re, s, c);
  scale := Exp(-Abs(aX.Im));
  q := scale * scale;
  z.Init(s * (1 + q), c * (1 - q));
  if aX.Im < 0 then z.Im := -z.Im;
  z := ScaledReciprocal(z);
  Result.Re := (2 * scale) * z.Re;
  Result.Im := (2 * scale) * z.Im;
end;

function dcSec(const aX: TCmplx128): TCmplx128;
var s, c, q, scale: Double;
    z: TCmplx128;
begin
  if Abs(aX.Im) <= 350 then
    exit(ScaledReciprocal(dcCos(aX)));
  SinCos(aX.Re, s, c);
  scale := Exp(-Abs(aX.Im));
  q := scale * scale;
  z.Init(c * (1 + q), -s * (1 - q));
  if aX.Im < 0 then z.Im := -z.Im;
  z := ScaledReciprocal(z);
  Result.Re := (2 * scale) * z.Re;
  Result.Im := (2 * scale) * z.Im;
end;

function dcCot(const aX: TCmplx128): TCmplx128;
{$if defined(CPUX86) or defined(FPC)}
const
  cPiHalfHi = Double(1.57079632673412561417);
  cPiHalfMid = Double(6.07710050630396597660E-11);
  cPiHalfLo = Double(2.02226624879595063154E-21);
{$endif}
var s, c, a, b, t, q, d, scale, u, v: Double;
{$if defined(CPUX86) or defined(FPC)}
    quadrant: Integer;
{$endif}
begin
  SinCos(aX.Re, s, c);
{$if defined(CPUX86) or defined(FPC)}
  // Correct x87 argument reduction near zeros of either component. The split
  // products are exact for these moderate arguments; tiny residuals survive.
  if (Min(Abs(s), Abs(c)) < 1E-8) and (Abs(aX.Re) < 1E5) then begin
    quadrant := Round(aX.Re / (Pi / 2));
    q := aX.Re - quadrant * cPiHalfHi;
    q := q - quadrant * cPiHalfMid;
    q := q - quadrant * cPiHalfLo;
    case quadrant and 3 of
      0: begin s := Sin(q); c := Cos(q); end;
      1: begin s := Cos(q); c := -Sin(q); end;
      2: begin s := -Sin(q); c := -Cos(q); end;
      3: begin s := -Cos(q); c := Sin(q); end;
    end;
  end;
{$endif}
  a := s;
  b := c;
  if Abs(aX.Im) <= 0.5 then begin
    // Tanh retains tiny arguments, unlike a difference of exponentials.
    t := {$ifdef FPC}dSinh(aX.Im) / dCosh(aX.Im){$else}Tanh(aX.Im){$endif};
    u := b * t;
    scale := Max(Abs(a), Abs(u));
    if scale < 1E-150 then begin
      // Avoid underflow when squaring a tiny cotangent denominator.
      u := u / scale;
      v := a / scale;
      d := v * v + u * u;
      Result.Re := ((b * v * (1 - t * t)) / d) / scale;
      Result.Im := ((t / scale) / d) / scale;
    end else begin
      d := a * a + u * u;
      Result.Re := (a * b * (1 - t * t)) / d;
      Result.Im := t / d;
    end;
  end else begin
    // Exp(-Abs(y)) squared avoids overflowing 2*Abs(y) for large finite y.
    q := Exp(-Abs(aX.Im));
    q := q * q;
    t := 1 - q;
    d := t * t + 4 * q * a * a;
    Result.Re := (4 * q * s * c) / d;
    Result.Im := (1 - q * q) / d;
    if aX.Im < 0 then Result.Im := -Result.Im;
  end;
  Result.Im := -Result.Im;
end;

function dcSinh(const aX: TCmplx128): TCmplx128;
var sine, cosine, hyperbolicSine, hyperbolicCosine: Double;
begin
  SinCos(aX.Im, sine, cosine);
  dSinhCosh(aX.Re, hyperbolicSine, hyperbolicCosine);
  Result.Re := hyperbolicSine * cosine;
  Result.Im := hyperbolicCosine * sine;
end;

function dcCosh(const aX: TCmplx128): TCmplx128;
var sine, cosine, hyperbolicSine, hyperbolicCosine: Double;
begin
  SinCos(aX.Im, sine, cosine);
  dSinhCosh(aX.Re, hyperbolicSine, hyperbolicCosine);
  Result.Re := hyperbolicCosine * cosine;
  Result.Im := hyperbolicSine * sine;
end;

function dcTanh(const aX: TCmplx128): TCmplx128;
var z: TCmplx128;
begin
  // tanh(z) = -i tan(i z); reuse the scaled tangent and its pole reduction.
  z.Init(-aX.Im, aX.Re);
  z := dcTan(z);
  Result.Init(z.Im, -z.Re);
end;

function dcCoth(const aX: TCmplx128): TCmplx128;
var a, b, d: Double;
begin
  a := 2 * aX.Re;
  b := 2 * aX.Im;
  d := 1 / (Cos(b) - Cosh(a));
  Result.Init(d * Sinh(a), d * Sin(b));
end;

function dcSech(const aX: TCmplx128): TCmplx128;
var c: TCmplx128;
    d: Double;
begin
  c := dcCosh(aX);
  d := 1 / (c.Re * c.Re + c.Im * c.Im);
  Result.Init(d * c.Re, -d * c.Im);
end;

function dcCsch(const aX: TCmplx128): TCmplx128;
var c: TCmplx128;
    d: Double;
begin
  c := dcSinh(aX);
  d := 1 / (c.Re * c.Re + c.Im * c.Im);
  Result.Init(d * c.Re, -d * c.Im);
end;

// Distances from +/-1 give the principal inverse without subtracting nearly
// equal complex logarithm operands. Compute acos's small real part directly.
procedure PrincipalArcSinCos(const aX: TCmplx128; out aSin, aCos: TCmplx128);
var x, y, r, s, a, aMinusX, am1, root, sine, cosine, imaginary, scale: Double;
begin
  x := Abs(aX.Re);
  y := Abs(aX.Im);
  scale := Max(x, y);
  if scale > 1E150 then begin
    sine := ArcTan2(x, y);
    cosine := ArcTan2(y, x);
    r := x / scale;
    s := y / scale;
    imaginary := Ln(scale) + 0.5 * Ln(r * r + s * s) + cLn2;
  end else
  if (y = 0) or (y < 1E-8 * Abs(1 - x)) then begin
    if x <= 1 then begin
      sine := ArcSin(x);
      cosine := ArcCos(x);
      if y = 0 then
        imaginary := 0
      else
        imaginary := y / (Sqrt(1 - x) * Sqrt(1 + x));
    end else begin
      root := Sqrt(x - 1) * Sqrt(x + 1);
      cosine := y / root;
      sine := Pi / 2 - cosine;
      imaginary := LnXP1((x - 1) + root);
    end;
  end else begin
    r := Hypot(x + 1, y);
    s := Hypot(x - 1, y);
    a := 0.5 * r + 0.5 * s;
    if x <= 1 then begin
      aMinusX := 0.5 * (y * (y / (r + x + 1)) + s + (1 - x));
      am1 := 0.5 * y * (y / (r + x + 1) + y / (s + (1 - x)));
    end else begin
      aMinusX := 0.5 * y * (y / (r + x + 1) + y / (s + (x - 1)));
      am1 := (x - 1) + aMinusX;
    end;
    root := Sqrt(aMinusX) * Sqrt(a + x);
    sine := ArcTan2(x, root);
    cosine := ArcTan2(root, x);
    imaginary := LnXP1(am1 + Sqrt(am1) * Sqrt(am1 + 2));
  end;
  if aX.Re < 0 then begin
    sine := -sine;
    cosine := Pi - cosine;
  end;
  if (aX.Im < 0) or ((aX.Im = 0) and (aX.Re >= 0)) then
    imaginary := -imaginary;
  aSin.Init(sine, imaginary);
  aCos.Init(cosine, -imaginary);
end;

function dcArcSin(const aX: TCmplx128): TCmplx128;
var cosine: TCmplx128;
begin
  PrincipalArcSinCos(aX, Result, cosine);
end;

function dcArcCos(const aX: TCmplx128): TCmplx128;
var sine: TCmplx128;
begin
  PrincipalArcSinCos(aX, sine, Result);
end;

function dcArcTan(const aX: TCmplx128): TCmplx128;
var x, y, d, scale, re, im: Double;
begin
  x := aX.Re;
  y := Abs(aX.Im);
  scale := Max(Abs(x), y);
  if scale < 1E-150 then exit(aX);
  if scale > 1E150 then begin
    re := x / scale;
    im := y / scale;
    Result.Re := Pi / 2;
    if x < 0 then Result.Re := -Result.Re;
    Result.Im := ((im / (re * re + im * im)) / scale);
  end else begin
    d := Hypot(x, 1 - y);
    if d < 1E-150 then
      Result.Im := 0.5 * (Ln(Hypot(x, 1 + y)) - Ln(d))
    else
      Result.Im := 0.25 * LnXP1((4 * y / d) / d);
    // Exactly on either imaginary cut the real part is positive Pi/2.
    if x = 0 then x := 0;
    Result.Re := 0.5 * ArcTan2(2 * x, (1 - y) * (1 + y) - x * x);
  end;
  if aX.Im < 0 then Result.Im := -Result.Im;
end;

function dcArcCsc(const aX: TCmplx128): TCmplx128;
begin
  Result := dcArcSin(ScaledReciprocal(aX));
end;

function dcArcSec(const aX: TCmplx128): TCmplx128;
begin
  Result := dcArcCos(ScaledReciprocal(aX));
end;

function dcArcCot(const aX: TCmplx128): TCmplx128;
begin
  if (aX.Re = 0) and (aX.Im = 0) then
    Result.Init(Pi / 2, 0)
  else
    Result := dcArcTan(ScaledReciprocal(aX));
end;

end.
