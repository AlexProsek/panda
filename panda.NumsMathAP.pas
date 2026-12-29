unit panda.NumsMathAP;

interface

uses
    Math
  , SysUtils
  , panda.NumsAP
  , panda.NumsLowLvl
  ;

// Returns Pi rounded to aBinDigits bits (positive). Higher-precision evaluations
// are cached privately for subsequent calls; cache access is synchronized.
function EvalPi(aBinDigits: Integer): TReal;

// Returns Euler's number rounded to aBinDigits bits (positive), independently
// stored. Above machine precision, a synchronized process-wide cache retains
// the highest requested precision plus one guard limb for subsequent calls.
function EvalE(aBinDigits: Integer): TReal;

function RealSin(const aA: TReal): TReal;
function RealCos(const aA: TReal): TReal;

// Returns tan(aA) or cot(aA), rounded to aA.BinDigitCount bits. aA is in radians.
// A zero denominator raises EDivByZero; in particular, cot(0) is undefined.
function RealTan(const aA: TReal): TReal;
function RealCot(const aA: TReal): TReal;

// Returns 1/sin(aA) or 1/cos(aA), with aA in radians, rounded to
// aA.BinDigitCount bits. A zero denominator raises EDivByZero.
function RealCsc(const aA: TReal): TReal;
function RealSec(const aA: TReal): TReal;

// Hyperbolic functions rounded to aA.BinDigitCount bits.
function RealSinh(const aA: TReal): TReal;
function RealCosh(const aA: TReal): TReal;
function RealTanh(const aA: TReal): TReal;

// Principal inverses in radians, rounded to aA.BinDigitCount bits.
// Precondition: -1 <= aA <= 1 (asserted). ArcSin is in [-Pi/2, Pi/2];
// ArcCos is in [0, Pi]. Endpoints and zero are supported.
function RealArcSin(const aA: TReal): TReal;
function RealArcCos(const aA: TReal): TReal;

// Principal ArcSin(1/aA) and ArcCos(1/aA), in radians, rounded to
// aA.BinDigitCount bits. Precondition: Abs(aA) >= 1 (asserted).
// ArcCsc is in [-Pi/2, Pi/2], excluding zero; ArcSec is in [0, Pi],
// excluding Pi/2. Both endpoints +/-1 are supported.
function RealArcCsc(const aA: TReal): TReal;
function RealArcSec(const aA: TReal): TReal;

// Returns ArcTan(1/aA) in radians, or Pi/2 at zero, rounded to
// aA.BinDigitCount bits. Negative nonzero inputs give negative results.
function RealArcCot(const aA: TReal): TReal;

// Evaluates sine and cosine of aA in radians, returning aSin and aCos rounded
// to aA.BinDigitCount bits. Shares argument reduction and series evaluation.
procedure RealSinCos(const aA: TReal; out aSin, aCos: TReal);

// Returns the principal arctangent of aA in radians, rounded to
// aA.BinDigitCount bits. Returns zero for zero input.
function RealArcTan(const aA: TReal): TReal;

function RealPower(const aA, aB: TReal): TReal; overload;
function RealExp(const aA: TReal): TReal; overload;

// Evaluates e^aA rounded to aBinDigits bits. aBinDigits must be positive.
// Uses an integer factorial series for e, followed by integer exponentiation.
function RealExp(aA: Integer; aBinDigits: Integer): TReal; overload;
function RealLn(const aA: TReal): TReal;
function RealLog2(const aA: TReal): TReal;
function RealLog10(const aA: TReal): TReal;

// Complex exponential. Both components are rounded to the minimum input
// component precision; the imaginary component is in radians.
function CmplxExp(const aZ: TCmplx): TCmplx;

// Principal logarithm of nonzero aZ: ln(Abs(aZ)) + i Arg(aZ).
// Components use the minimum input precision. The argument is in (-Pi, Pi],
// subject to rounding; signed zeros do not select a side of the branch cut.
function CmplxLn(const aZ: TCmplx): TCmplx;

function CmplxSqrt(const aX: TCmplx): TCmplx;

// Returns the principal argument of aZ in radians in (-Pi, Pi], subject to
// rounding to Min(aZ.Re.BinDigitCount, aZ.Im.BinDigitCount) bits.
// Returns Pi on the negative real axis and zero at the origin.
function CmplxArg(const aZ: TCmplx): TReal;

// Complex trigonometric functions with aA in radians. Both result components are
// rounded to Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount) bits.
// Tan and Cot raise EDivByZero for a zero denominator; Cot(0) is undefined.
function CmplxSin(const aA: TCmplx): TCmplx;
function CmplxCos(const aA: TCmplx): TCmplx;
function CmplxTan(const aA: TCmplx): TCmplx;
function CmplxCot(const aA: TCmplx): TCmplx;

// Reciprocal sine and cosine, in radians, with the same precision rule above.
// A zero denominator raises EDivByZero; Csc(0) is undefined.
function CmplxCsc(const aA: TCmplx): TCmplx;
function CmplxSec(const aA: TCmplx): TCmplx;

// Complex hyperbolic functions. Both result components are rounded to the
// minimum input component precision. Tanh raises EDivByZero for a zero
// denominator (the poles are on the imaginary axis).
function CmplxSinh(const aA: TCmplx): TCmplx;
function CmplxCosh(const aA: TCmplx): TCmplx;
function CmplxTanh(const aA: TCmplx): TCmplx;

// Principal complex inverses in radians, with the same precision rule above.
// ArcSin/ArcCos have real-axis cuts outside [-1, 1]. On these cuts ArcSin(x)
// has imaginary sign opposite to x, and ArcCos = Pi/2 - ArcSin.
function CmplxArcSin(const aA: TCmplx): TCmplx;
function CmplxArcCos(const aA: TCmplx): TCmplx;

// Principal ArcSin(1/aA) and ArcCos(1/aA), with the same precision rule above.
// Real-axis cuts lie in (-1, 0) and (0, 1). Exactly on these cuts ArcCsc(x)
// has imaginary sign opposite to x, and ArcSec = Pi/2 - ArcCsc.
// Both raise EDivByZero at zero; signed zeros do not select a cut side.
function CmplxArcCsc(const aA: TCmplx): TCmplx;
function CmplxArcSec(const aA: TCmplx): TCmplx;

// ArcTan has imaginary-axis cuts beyond +/-i. Exactly on either cut its real
// part is Pi/2 (the logarithm uses argument Pi on the negative real axis).
// ArcCot(z) = ArcTan(1/z), except ArcCot(0) = Pi/2. Both raise EDivByZero at
// +/-i. Signed zeros do not select a side of a branch cut.
function CmplxArcTan(const aA: TCmplx): TCmplx;
function CmplxArcCot(const aA: TCmplx): TCmplx;

implementation

uses
    SyncObjs
  ;

var
  g_Pi: TReal;
  g_PiBinDigits: Integer;
  g_PiLock: TCriticalSection;
  g_E: TReal;
  g_EBinDigits: Integer;
  g_ELock: TCriticalSection;

function CalculatePi(aBinDigits: Integer): TReal;
var p, pw, k: Integer;
    a, b, t, half, an, bn, diff: TReal;
begin
  Assert(aBinDigits > 0);

  p := aBinDigits;
  // One extra limb, same guard as RealExp and RealSqrt.
  pw := p + W_BIT_COUNT;
  half.Init(0.5, pw);
  a := TReal.One(pw);
  b := RealSqrt(half);
  t.Init(0.25, pw);
  k := 0;

  repeat
    an := (a + b) * half;
    bn := RealSqrt(a * b);
    diff := a - an;
    diff := diff * diff;
    diff.Exponent := diff.Exponent + k;
    t := t - diff;
    Inc(k);
    a := an;
    b := bn;
    diff := a - b;
  // Exponent settles at -pw when a and b differ by one unit in the last place.
  until diff.IsZeroQ or (diff.Exponent <= -pw);

  a := a + b;
  t.Exponent := t.Exponent + 2;
  Result := (a * a) / t;
  Result := Result.BinaryRoundTo(p);
end;

function EvalPi(aBinDigits: Integer): TReal;
var pw: Integer;
begin
  Assert(aBinDigits > 0);
  if aBinDigits <= 53 then begin
    Result.Init(Pi, aBinDigits);
    Result := Result.BinaryRoundTo(aBinDigits);
    exit;
  end;

  pw := aBinDigits + W_BIT_COUNT;
  g_PiLock.Acquire;
  try
    if g_PiBinDigits < pw then begin
      g_Pi := CalculatePi(pw);
      g_PiBinDigits := pw;
    end;
    // The extra limb ensures BinaryRoundTo allocates a separate fraction.
    Result := g_Pi.BinaryRoundTo(aBinDigits);
  finally
    g_PiLock.Release;
  end;
end;

function EvalE(aBinDigits: Integer): TReal;
var pw: Integer;
begin
  Assert(aBinDigits > 0);
{$ifndef FPC}
  if aBinDigits <= 53 then begin
    Result.Init(Exp(1), aBinDigits);
    Result := Result.BinaryRoundTo(aBinDigits);
    exit;
  end;
{$endif}

  pw := aBinDigits + W_BIT_COUNT;
  g_ELock.Acquire;
  try
    if g_EBinDigits < pw then begin
      g_E := RealExp(1, pw);
      g_EBinDigits := pw;
    end;
    // The extra limb ensures BinaryRoundTo allocates a separate fraction.
    Result := g_E.BinaryRoundTo(aBinDigits);
  finally
    g_ELock.Release;
  end;
end;

function InQuarterPi(const aA: TReal): Boolean;
begin
  if aA.IsZeroQ or (aA.Exponent < -1) then exit(True);
  if aA.Exponent > -1 then exit(False);
  Result := Abs(aA.AsDouble) <= Pi / 4;
end;

function QuadrantIndex(const aN: TInteger): Integer;
var m: TInteger;
begin
  m := aN.Abs mod 4;
  Result := Integer(m);
  if aN.Signum < 0 then
    Result := (4 - Result) and 3;
end;

// aR is in [-Pi/4, Pi/4]. aQuad is n mod 4 for aA = n * (Pi/2) + aR.
procedure ReduceToQuarterPi(const aA: TReal; aPw: Integer;
  out aR: TReal; out aQuad: Integer);
var ea, piBits, neededBits: Integer;
    x, halfPi, quarter, q, half: TReal;
    n: TInteger;
begin
  if InQuarterPi(aA) then begin
    aR := aA.BinaryRoundTo(aPw);
    aQuad := 0;
    exit;
  end;

  ea := aA.Exponent;
  piBits := aPw + Max(ea + 1, 0);
  repeat
    halfPi := EvalPi(piBits);
    halfPi.Exponent := halfPi.Exponent - 1;

    x := aA.BinaryRoundTo(piBits);
    q := x / halfPi;
    half.Init(0.5, q.BinDigitCount);
    if q.Signum < 0 then
      n := (q - half).IntegerPart
    else
      n := (q + half).IntegerPart;
    aR := x - n * halfPi;

    // Near a multiple of Pi/2 the remainder needs relative, rather than
    // merely absolute, accuracy. Recover the bits lost to subtraction.
    if aR.IsZeroQ then
      neededBits := piBits + aPw
    else
      neededBits := aPw + Max(ea + 1, 0) + Max(-aR.Exponent, 0);
    if neededBits <= piBits then break;
    piBits := neededBits;
  until False;

  quarter := halfPi;
  quarter.Exponent := quarter.Exponent - 1;
  if aR.Abs > quarter then begin
    if aR.Signum < 0 then begin
      aR := aR + halfPi;
      n := n - 1;
    end else begin
      aR := aR - halfPi;
      n := n + 1;
    end;
  end;

  aQuad := QuadrantIndex(n);
  aR := aR.BinaryRoundTo(aPw);
end;

function SinSeries(const aR: TReal; aPw: Integer): TReal;
var y, term: TReal;
    den: TInteger;
    k, lim: Integer;
    kk: Int64;
begin
  if aR.IsZeroQ then exit(TReal.Zero(aPw));

  y := aR * aR;
  Result := aR;
  term := aR;
  lim := aR.Exponent - aPw;
  k := 0;
  repeat
    Inc(k);
    kk := k;
    den := (2 * kk) * (2 * kk + 1);
    term := term * y / den;
    term.Signum := -term.Signum;
    Result := Result + term;
  until term.IsZeroQ or (term.Exponent < lim);
end;

function CosSeries(const aR: TReal; aPw: Integer): TReal;
var y, term: TReal;
    den: TInteger;
    k, lim: Integer;
    kk: Int64;
begin
  y := aR * aR;
  Result := TReal.One(aPw);
  term := Result;
  lim := -aPw;
  k := 0;
  repeat
    Inc(k);
    kk := k;
    den := (2 * kk - 1) * (2 * kk);
    term := term * y / den;
    term.Signum := -term.Signum;
    Result := Result + term;
  until term.IsZeroQ or (term.Exponent < lim);
end;

function QuadrantValue(const aSinVal, aCosVal: TReal; aQuad: Integer;
  aWantSin: Boolean): TReal;
begin
  case aQuad of
    0: if aWantSin then Result := aSinVal else Result := aCosVal;
    1: if aWantSin then Result := aCosVal else Result := -aSinVal;
    2: if aWantSin then Result := -aSinVal else Result := -aCosVal;
  else
    if aWantSin then Result := -aCosVal else Result := aSinVal;
  end;
end;

function RealSin(const aA: TReal): TReal;
var p: Integer;
    c: TReal;
begin
  p := aA.BinDigitCount;
  if aA.IsZeroQ then exit(TReal.Zero(p));
  if (p <= 53) and InQuarterPi(aA) then begin
    Result.Init(Sin(aA.AsDouble), p);
    Result := Result.BinaryRoundTo(p);
    exit;
  end;

  RealSinCos(aA, Result, c);
end;

function RealCos(const aA: TReal): TReal;
var p: Integer;
    s: TReal;
begin
  p := aA.BinDigitCount;
  if aA.IsZeroQ then exit(TReal.One(p));
  if (p <= 53) and InQuarterPi(aA) then begin
    Result.Init(Cos(aA.AsDouble), p);
    Result := Result.BinaryRoundTo(p);
    exit;
  end;

  RealSinCos(aA, s, Result);
end;

procedure RealSinCos(const aA: TReal; out aSin, aCos: TReal);
var p, pw, quad: Integer;
    r, s, c: TReal;
begin
  p := aA.BinDigitCount;
  if aA.IsZeroQ then begin
    aSin := TReal.Zero(p);
    aCos := TReal.One(p);
    exit;
  end;
  if (p <= 53) and InQuarterPi(aA) then begin
    s.Init(Sin(aA.AsDouble), p);
    c.Init(Cos(aA.AsDouble), p);
    aSin := s.BinaryRoundTo(p);
    aCos := c.BinaryRoundTo(p);
    exit;
  end;

  pw := p + W_BIT_COUNT;
  ReduceToQuarterPi(aA, pw, r, quad);
  s := SinSeries(r, pw);
  c := CosSeries(r, pw);
  aSin := QuadrantValue(s, c, quad, True).BinaryRoundTo(p);
  aCos := QuadrantValue(s, c, quad, False).BinaryRoundTo(p);
end;

// aT is in [0, 1] and already has aPw bits of working precision.
function ArcTanUnitInterval(const aT: TReal; aPw: Integer): TReal;
var u, one, threshold, y, power, term: TReal;
    den: TInteger;
    k, lim: Integer;
begin
  Assert(aT.IsZeroQ or (aT.Signum > 0));
  Assert(aT <= 1);
  if aT.IsZeroQ then exit(TReal.Zero(aPw));

  one := TReal.One(aPw);
  threshold := one.Mul2Exp(-4);
  u := aT;
  k := 0;
  while u > threshold do begin
    u := u / (one + RealSqrt(one + u * u));
    Inc(k);
  end;

  y := -(u * u);
  power := u;
  Result := u;
  den := 1;
  lim := u.Exponent - aPw;
  repeat
    power := power * y;
    den := den + 2;
    term := power / den;
    Result := Result + term;
  until term.IsZeroQ or (term.Exponent < lim);

  Result := Result.Mul2Exp(k);
end;

function RealArcTan(const aA: TReal): TReal;
var p, pw: Integer;
    a: TReal;
begin
  p := aA.BinDigitCount;
  if aA.IsZeroQ then exit(TReal.Zero(p));

  pw := p + W_BIT_COUNT;
  a := aA.Abs.BinaryRoundTo(pw);
  if a > 1 then
    Result := EvalPi(pw).Mul2Exp(-1) - ArcTanUnitInterval(a.Reciprocal, pw)
  else
    Result := ArcTanUnitInterval(a, pw);
  Result.Signum := aA.Signum;
  Result := Result.BinaryRoundTo(p);
end;

function RealTan(const aA: TReal): TReal;
var s, c: TReal;
begin
  RealSinCos(aA.BinaryRoundTo(aA.BinDigitCount + W_BIT_COUNT), s, c);
  Result := (s / c).BinaryRoundTo(aA.BinDigitCount);
end;

function RealCot(const aA: TReal): TReal;
var s, c: TReal;
begin
  RealSinCos(aA.BinaryRoundTo(aA.BinDigitCount + W_BIT_COUNT), s, c);
  Result := (c / s).BinaryRoundTo(aA.BinDigitCount);
end;

function RealCsc(const aA: TReal): TReal;
begin
  Result := RealSin(aA.BinaryRoundTo(aA.BinDigitCount + W_BIT_COUNT));
  Result := Result.Reciprocal.BinaryRoundTo(aA.BinDigitCount);
end;

function RealSec(const aA: TReal): TReal;
begin
  Result := RealCos(aA.BinaryRoundTo(aA.BinDigitCount + W_BIT_COUNT));
  Result := Result.Reciprocal.BinaryRoundTo(aA.BinDigitCount);
end;

function RealArcSin(const aA: TReal): TReal;
var p, pw: Integer;
    x, one, t: TReal;
begin
  Assert((aA >= -1) and (aA <= 1));
  p := aA.BinDigitCount;
  if aA.IsZeroQ then exit(TReal.Zero(p));

  pw := p + W_BIT_COUNT;
  x := aA.BinaryRoundTo(pw);
  one := TReal.One(pw);
  if x.Abs = one then begin
    Result := EvalPi(pw).Mul2Exp(-1);
    Result.Signum := x.Signum;
  end else begin
    t := RealSqrt((one - x) * (one + x));
    Result := RealArcTan(x / t);
  end;
  Result := Result.BinaryRoundTo(p);
end;

function RealArcCos(const aA: TReal): TReal;
var p, pw: Integer;
    x, one: TReal;
begin
  Assert((aA >= -1) and (aA <= 1));
  p := aA.BinDigitCount;
  pw := p + W_BIT_COUNT;
  x := aA.Abs.BinaryRoundTo(pw);
  one := TReal.One(pw);
  if x = one then
    Result := TReal.Zero(pw)
  else
    Result := RealArcTan(RealSqrt((one - x) / (one + x))).Mul2Exp(1);
  if aA.Signum < 0 then
    Result := EvalPi(pw) - Result;
  Result := Result.BinaryRoundTo(p);
end;

function RealArcCot(const aA: TReal): TReal;
var p, pw: Integer;
begin
  p := aA.BinDigitCount;
  pw := p + W_BIT_COUNT;
  if aA.IsZeroQ then
    Result := EvalPi(pw).Mul2Exp(-1)
  else
    Result := RealArcTan(aA.BinaryRoundTo(pw).Reciprocal);
  Result := Result.BinaryRoundTo(p);
end;

// Forming 1/x loses relative accuracy in its distance from +/-1. Recover
// those bits before passing the reciprocal to an inverse with a branch point.
function ReciprocalInversePrecision(const aX: TReal; aP: Integer): Integer;
var delta: TReal;
begin
  Result := aP + W_BIT_COUNT;
  delta := aX.Abs - TReal.One(aX.BinDigitCount);
  if not delta.IsZeroQ then
    Result := Result + Max(-delta.Exponent, 0);
end;

function RealArcCsc(const aA: TReal): TReal;
var pw: Integer;
    x: TReal;
begin
  Assert(aA.Abs >= 1);
  pw := ReciprocalInversePrecision(aA, aA.BinDigitCount);
  x := aA.BinaryRoundTo(pw).Reciprocal;
  Result := RealArcSin(x).BinaryRoundTo(aA.BinDigitCount);
end;

function RealArcSec(const aA: TReal): TReal;
var pw: Integer;
    x: TReal;
begin
  Assert(aA.Abs >= 1);
  pw := ReciprocalInversePrecision(aA, aA.BinDigitCount);
  x := aA.BinaryRoundTo(pw).Reciprocal;
  Result := RealArcCos(x).BinaryRoundTo(aA.BinDigitCount);
end;

function RealPower(const aA, aB: TReal): TReal;
begin
  Result := RealExp(aB * RealLn(aA));
end;

{$ifdef FPC}

function RealPower(const aA: TReal; aB: Integer): TReal;
var ib: TInteger;
begin
  ib.Init(aB);
  Result := RealPower(aA, ib);
end;

{$endif}

function ExpIterCount(aPrecision: Integer): Integer;
var logFactorial: Double;
begin
  // For |x| <= 1, the tail after degree n is less than 2/(n+1)!.
  // Sum logarithms to bound it without converting arbitrary-precision values.
  Result := 1;
  logFactorial := 0;
  while logFactorial < aPrecision + 2 do begin
    Inc(Result);
    logFactorial := logFactorial + Log2(Result);
  end;
end;

function RealExp(const aA: TReal): TReal;
var J, iterCnt, p, pw, ea: Integer;
    X, u: TReal;
    i: TInteger;
begin
  ea := aA.Exponent;
  p := aA.BinDigitCount;
  // Integer exponentiation amplifies relative error by 2^(ea+2).
  pw := p + W_BIT_COUNT + Max(ea + 2, 0);

  u := TReal.One(pw);
  Result := TReal.One(pw);
  X := aA.BinaryRoundTo(pw);
  if ea >= 0 then
    X.Exponent := -2;
  X.Signum := 1;

  iterCnt := ExpIterCount(pw);
  J := iterCnt;
  while J > 0 do begin
    Result := Result * (X / J) + u;
    Dec(J);
  end;

  if ea >= 0 then begin
    i := TInteger.Power(2, ea + 2);
    Result := Result.IntPower(i);
  end;
  if aA.Signum < 1 then
    Result := Result.Reciprocal;
  Result := Result.BinaryRoundTo(p);
end;

function RealExp(aA: Integer; aBinDigits: Integer): TReal;
var pw, k: Integer;
    n, d, exponent: TInteger;
    den: TReal;
begin
  Assert(aBinDigits > 0);
  if aA = 0 then exit(TReal.One(aBinDigits));

  exponent := aA;
  // Raising e to aA amplifies its relative error by approximately Abs(aA).
  pw := aBinDigits + W_BIT_COUNT + exponent.DigitCount;
  n := 1;
  d := 1;
  k := 1;
  repeat
    // n / d = 1 + 1/1! + ... + 1/k!, with d = k!.
    n := n * k + 1;
    d := d * k;
    Inc(k);
  // The omitted tail is less than 1/d.
  until d.DigitCount > pw + 2;

  Result.Init(n, pw);
  den.Init(d, pw);
  Result := Result / den;
  Result := Result.IntPower(aA);
  Result := Result.BinaryRoundTo(aBinDigits);
end;

function RealLn(const aA: TReal): TReal;
var p, pw, ea: Integer;
    A, t, yExp: TReal;
begin
  p := aA.BinDigitCount;
  pw := p + W_BIT_COUNT;
  ea := aA.Exponent;
  A := aA.BinaryRoundTo(pw);
  if Abs(ea) > 1 then
    A.Exponent := 0;
  Result.Init(Ln(A.AsDouble), pw);
  pw := -p;
  repeat
    yExp := RealExp(Result);
    t := 2 * (A - yExp) / (A + yExp);
    Result := Result + t;
  until (t.Exponent < pw) or t.IsZeroQ;

  if Abs(ea) > 1 then begin
    A.Init(2, Result.BinDigitCount);
    Result := Result + ea * RealLn(A);
  end;
  Result := Result.BinaryRoundTo(p);
end;

function RealLog2(const aA: TReal): TReal;
var b: TReal;
begin
  b.Init(2, aA.BinDigitCount);
  Result := RealLn(aA) / RealLn(b);
end;

function RealLog10(const aA: TReal): TReal;
var b: TReal;
begin
  b.Init(10, aA.BinDigitCount);
  Result := RealLn(aA) / RealLn(b);
end;

function CmplxArg(const aZ: TCmplx): TReal;
var p, pw: Integer;
    x, y, piVal: TReal;
    swapped: Boolean;
begin
  p := Min(aZ.Re.BinDigitCount, aZ.Im.BinDigitCount);
  if aZ.Im.IsZeroQ then begin
    if aZ.Re.IsZeroQ or (aZ.Re.Signum > 0) then
      Result := TReal.Zero(p)
    else
      Result := EvalPi(p);
    exit;
  end;

  pw := p + W_BIT_COUNT;
  if aZ.Re.IsZeroQ then begin
    Result := EvalPi(pw).Mul2Exp(-1);
  end else begin
    x := aZ.Re.Abs.BinaryRoundTo(pw);
    y := aZ.Im.Abs.BinaryRoundTo(pw);
    swapped := y > x;
    if swapped then
      Result := ArcTanUnitInterval(x / y, pw)
    else
      Result := ArcTanUnitInterval(y / x, pw);

    if swapped or (aZ.Re.Signum < 0) then begin
      piVal := EvalPi(pw);
      if swapped then
        Result := piVal.Mul2Exp(-1) - Result;
      if aZ.Re.Signum < 0 then
        Result := piVal - Result;
    end;
  end;
  Result.Signum := aZ.Im.Signum;
  Result := Result.BinaryRoundTo(p);
end;

function CmplxSqrt(const aX: TCmplx): TCmplx;
var r, x, y, a, b: TReal;
begin
  r := aX.Abs;
  if r.IsZeroQ then exit(TCmplx.Zero);

  x := aX.Re;
  y := aX.Im;
  if x >= 0 then begin
    a := RealSqrt((r + x).Mul2Exp(-1));
    b :=  y / a.Mul2Exp(1);
  end else begin
    b := y.Signum * RealSqrt((r - x).Mul2Exp(-1));
    a := y / b.Mul2Exp(1);
  end;
  Result.Init(a, b);
end;

function RoundCmplx(const aZ: TCmplx; aP: Integer): TCmplx;
begin
  Result.Init(aZ.Re.BinaryRoundTo(aP), aZ.Im.BinaryRoundTo(aP));
end;

// An exponent span including unity bounds cancellation in the logarithmic
// inverse formulas, including squaring tiny components near a branch point.
function InverseWorkPrecision(const aZ: TCmplx; aP: Integer): Integer;
var lo, hi: Integer;
begin
  lo := 0;
  hi := 0;
  if not aZ.Re.IsZeroQ then begin
    lo := Min(lo, aZ.Re.Exponent);
    hi := Max(hi, aZ.Re.Exponent);
  end;
  if not aZ.Im.IsZeroQ then begin
    lo := Min(lo, aZ.Im.Exponent);
    hi := Max(hi, aZ.Im.Exponent);
  end;
  Result := aP + W_BIT_COUNT + 2 * (hi - lo);
end;

procedure SinhCosh(const aY: TReal; out aSinh, aCosh: TReal);
var p, k: Integer;
    y2, sTerm, cTerm, e, inv: TReal;
    den: TInteger;
    kk: Int64;
begin
  p := aY.BinDigitCount;
  if aY.IsZeroQ then begin
    aSinh := TReal.Zero(p);
    aCosh := TReal.One(p);
    exit;
  end;

  if aY.Abs <= TReal.One(p).Mul2Exp(-1) then begin
    y2 := aY * aY;
    aSinh := aY;
    aCosh := TReal.One(p);
    sTerm := aY;
    cTerm := aCosh;
    k := 0;
    repeat
      Inc(k);
      kk := k;
      den := (2 * kk) * (2 * kk + 1);
      sTerm := sTerm * y2 / den;
      den := (2 * kk - 1) * (2 * kk);
      cTerm := cTerm * y2 / den;
      aSinh := aSinh + sTerm;
      aCosh := aCosh + cTerm;
    until (sTerm.IsZeroQ or (sTerm.Exponent < aY.Exponent - p)) and
      (cTerm.IsZeroQ or (cTerm.Exponent < -p));
  end else begin
    e := RealExp(aY.Abs);
    inv := e.Reciprocal;
    aSinh := (e - inv).Mul2Exp(-1);
    aSinh.Signum := aY.Signum;
    aCosh := (e + inv).Mul2Exp(-1);
  end;
end;

function RealSinh(const aA: TReal): TReal;
var c: TReal;
begin
  SinhCosh(aA.BinaryRoundTo(aA.BinDigitCount + W_BIT_COUNT), Result, c);
  Result := Result.BinaryRoundTo(aA.BinDigitCount);
end;

function RealCosh(const aA: TReal): TReal;
var s: TReal;
begin
  SinhCosh(aA.BinaryRoundTo(aA.BinDigitCount + W_BIT_COUNT), s, Result);
  Result := Result.BinaryRoundTo(aA.BinDigitCount);
end;

function RealTanh(const aA: TReal): TReal;
var p, pw: Integer;
    x, one, s, c, q: TReal;
begin
  p := aA.BinDigitCount;
  if aA.IsZeroQ then exit(TReal.Zero(p));

  pw := p + W_BIT_COUNT;
  x := aA.Abs.BinaryRoundTo(pw);
  one := TReal.One(pw);
  if x <= one.Mul2Exp(-1) then begin
    SinhCosh(x, s, c);
    Result := s / c;
  end else if x > pw then begin
    // 1 - tanh(x) < 2*exp(-2*x), below half an ulp at p bits here.
    Result := one;
  end else begin
    q := RealExp(-x.Mul2Exp(1));
    Result := (one - q) / (one + q);
  end;
  Result.Signum := aA.Signum;
  Result := Result.BinaryRoundTo(p);
end;

procedure CmplxSinCos(const aZ: TCmplx; out aSin, aCos: TCmplx);
var p, pw: Integer;
    s, c, sh, ch: TReal;
begin
  p := Min(aZ.Re.BinDigitCount, aZ.Im.BinDigitCount);
  pw := p + W_BIT_COUNT;
  RealSinCos(aZ.Re.BinaryRoundTo(pw), s, c);
  SinhCosh(aZ.Im.BinaryRoundTo(pw), sh, ch);
  aSin.Init((s * ch).BinaryRoundTo(p), (c * sh).BinaryRoundTo(p));
  aCos.Init((c * ch).BinaryRoundTo(p), (-(s * sh)).BinaryRoundTo(p));
end;

function CmplxSin(const aA: TCmplx): TCmplx;
var c: TCmplx;
begin
  CmplxSinCos(aA, Result, c);
end;

function CmplxCos(const aA: TCmplx): TCmplx;
var s: TCmplx;
begin
  CmplxSinCos(aA, s, Result);
end;

function CmplxTanCot(const aZ: TCmplx; aCot: Boolean): TCmplx;
var p, pw: Integer;
    x, y, s, c, sh, ch, one, q, d, re, im: TReal;
begin
  p := Min(aZ.Re.BinDigitCount, aZ.Im.BinDigitCount);
  if aZ.Im.IsZeroQ then begin
    x := aZ.Re.BinaryRoundTo(p);
    if aCot then
      re := RealCot(x)
    else
      re := RealTan(x);
    Result.Init(re, TReal.Zero(p));
    exit;
  end;

  pw := p + W_BIT_COUNT;
  x := aZ.Re.BinaryRoundTo(pw);
  y := aZ.Im.BinaryRoundTo(pw);
  one := TReal.One(pw);
  RealSinCos(x, s, c);
  if y.Abs <= one.Mul2Exp(-1) then begin
    SinhCosh(y, sh, ch);
    if aCot then
      d := s * s + sh * sh
    else
      d := c * c + sh * sh;
    re := s * c / d;
    im := sh * ch / d;
  end else begin
    // Scale numerator and denominator by 2*Exp(-2*Abs(y)).
    q := RealExp(-y.Abs.Mul2Exp(1));
    d := one - q;
    if aCot then
      d := d * d + (q * s * s).Mul2Exp(2)
    else
      d := d * d + (q * c * c).Mul2Exp(2);
    re := (q * s * c).Mul2Exp(2) / d;
    im := (one - q * q) / d;
    im.Signum := y.Signum;
  end;
  if aCot then im := -im;
  Result.Init(re.BinaryRoundTo(p), im.BinaryRoundTo(p));
end;

function CmplxTan(const aA: TCmplx): TCmplx;
begin
  Result := CmplxTanCot(aA, False);
end;

function CmplxCot(const aA: TCmplx): TCmplx;
begin
  Result := CmplxTanCot(aA, True);
end;

function CmplxCsc(const aA: TCmplx): TCmplx;
var p: Integer;
begin
  p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
  Result := CmplxSin(RoundCmplx(aA, p + W_BIT_COUNT));
  Result := RoundCmplx(Result.Reciprocal, p);
end;

function CmplxSec(const aA: TCmplx): TCmplx;
var p: Integer;
begin
  p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
  Result := CmplxCos(RoundCmplx(aA, p + W_BIT_COUNT));
  Result := RoundCmplx(Result.Reciprocal, p);
end;

function CmplxSinh(const aA: TCmplx): TCmplx;
var p: Integer;
    z: TCmplx;
begin
  if aA.Im.IsZeroQ then begin
    p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
    Result.Init(RealSinh(aA.Re.BinaryRoundTo(p)), TReal.Zero(p));
    exit;
  end;

  // sinh(z) = -i*sin(i*z).
  z.Init(-aA.Im, aA.Re);
  z := CmplxSin(z);
  Result.Init(z.Im, -z.Re);
end;

function CmplxCosh(const aA: TCmplx): TCmplx;
var p: Integer;
    z: TCmplx;
begin
  if aA.Im.IsZeroQ then begin
    p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
    Result.Init(RealCosh(aA.Re.BinaryRoundTo(p)), TReal.Zero(p));
    exit;
  end;

  z.Init(-aA.Im, aA.Re);
  Result := CmplxCos(z);
end;

function CmplxTanh(const aA: TCmplx): TCmplx;
var p: Integer;
    z: TCmplx;
begin
  if aA.Im.IsZeroQ then begin
    p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
    Result.Init(RealTanh(aA.Re.BinaryRoundTo(p)), TReal.Zero(p));
    exit;
  end;

  // The scaled complex tangent retains tiny imaginary parts for large Re(z).
  z.Init(-aA.Im, aA.Re);
  z := CmplxTan(z);
  Result.Init(z.Im, -z.Re);
end;

function CmplxExp(const aZ: TCmplx): TCmplx;
var p, pw: Integer;
    r, s, c: TReal;
begin
  p := Min(aZ.Re.BinDigitCount, aZ.Im.BinDigitCount);
  pw := p + W_BIT_COUNT;
  r := RealExp(aZ.Re.BinaryRoundTo(pw));
  RealSinCos(aZ.Im.BinaryRoundTo(pw), s, c);
  Result.Init((r * c).BinaryRoundTo(p), (r * s).BinaryRoundTo(p));
end;

function CmplxLn(const aZ: TCmplx): TCmplx;
begin
  Result.Init(RealLn(aZ.Abs), CmplxArg(aZ));
end;

// ln(1+x), x >= 0. The atanh series retains relative accuracy for tiny x.
function LnOnePlus(const aX: TReal): TReal;
var p: Integer;
    one, t, t2, power, term: TReal;
    den: TInteger;
begin
  Assert(aX.IsZeroQ or (aX.Signum > 0));
  p := aX.BinDigitCount;
  if aX.IsZeroQ then exit(TReal.Zero(p));
  one := TReal.One(p);
  if aX > one.Mul2Exp(-1) then exit(RealLn(one + aX));

  t := aX / (2 * one + aX);
  t2 := t * t;
  power := t;
  Result := t;
  den := 1;
  repeat
    power := power * t2;
    den := den + 2;
    term := power / den;
    Result := Result + term;
  until term.IsZeroQ or (term.Exponent < t.Exponent - p);
  Result := Result.Mul2Exp(1);
end;

function CmplxArcSin(const aA: TCmplx): TCmplx;
var p, pw: Integer;
    z, u: TCmplx;
    one: TReal;
    negate, conjugate: Boolean;
begin
  p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
  if aA.Im.IsZeroQ and (aA.Re.Abs <= 1) then begin
    Result.Init(RealArcSin(aA.Re.BinaryRoundTo(p)), TReal.Zero(p));
    exit;
  end;

  pw := InverseWorkPrecision(aA, p);
  z := RoundCmplx(aA, pw);
  one := TReal.One(pw);
  // In the fourth quadrant sqrt(1-z*z) + i*z avoids cancellation.
  negate := not z.Re.IsZeroQ and (z.Re.Signum < 0);
  if negate then z := -z;
  conjugate := not z.Im.IsZeroQ and (z.Im.Signum > 0);
  if conjugate then z := z.Conjugate;
  u := z * z;
  u.Init(one - u.Re, -u.Im);
  // Ignore the sign of zero on the negative-real-axis square-root cut.
  if u.Im.IsZeroQ then u.Im := TReal.Zero(pw);
  u := CmplxSqrt(u);
  u.Init(u.Re - z.Im, u.Im + z.Re);
  u := CmplxLn(u);
  Result.Init(u.Im, -u.Re);
  if conjugate then Result := Result.Conjugate;
  if negate then Result := -Result;
  Result := RoundCmplx(Result, p);
end;

function CmplxArcCos(const aA: TCmplx): TCmplx;
var p, pw: Integer;
    z: TCmplx;
begin
  p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
  if aA.Im.IsZeroQ and (aA.Re.Abs <= 1) then begin
    Result.Init(RealArcCos(aA.Re.BinaryRoundTo(p)), TReal.Zero(p));
    exit;
  end;

  pw := InverseWorkPrecision(aA, p);
  z := CmplxArcSin(RoundCmplx(aA, pw));
  Result.Init((EvalPi(pw).Mul2Exp(-1) - z.Re).BinaryRoundTo(p),
    (-z.Im).BinaryRoundTo(p));
end;

function CmplxArcTan(const aA: TCmplx): TCmplx;
var p, pw: Integer;
    x, y, one, d, im: TReal;
    z: TCmplx;
begin
  p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
  if aA.Im.IsZeroQ then begin
    Result.Init(RealArcTan(aA.Re.BinaryRoundTo(p)), TReal.Zero(p));
    exit;
  end;

  pw := InverseWorkPrecision(aA, p);
  x := aA.Re.BinaryRoundTo(pw);
  y := aA.Im.Abs.BinaryRoundTo(pw);
  one := TReal.One(pw);
  d := one - y;
  d := x * x + d * d;
  // Also supplies EDivByZero at +/-i, where no finite result exists.
  im := LnOnePlus(y.Mul2Exp(2) / d).Mul2Exp(-2);
  im.Signum := aA.Im.Signum;
  z.Init(one - x * x - y * y, x.Mul2Exp(1));
  Result.Init(CmplxArg(z).Mul2Exp(-1).BinaryRoundTo(p), im.BinaryRoundTo(p));
end;

function CmplxArcCot(const aA: TCmplx): TCmplx;
var p, pw: Integer;
    z: TCmplx;
begin
  p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
  if aA.Im.IsZeroQ then begin
    Result.Init(RealArcCot(aA.Re.BinaryRoundTo(p)), TReal.Zero(p));
    exit;
  end;

  pw := p + W_BIT_COUNT;
  z := RoundCmplx(aA, pw).Reciprocal;
  Result := RoundCmplx(CmplxArcTan(z), p);
end;

function CmplxArcCsc(const aA: TCmplx): TCmplx;
var p, pw: Integer;
    z: TCmplx;
begin
  p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
  pw := Max(InverseWorkPrecision(aA, p), ReciprocalInversePrecision(aA.Re, p));
  z := RoundCmplx(aA, pw).Reciprocal;
  Result := RoundCmplx(CmplxArcSin(z), p);
end;

function CmplxArcSec(const aA: TCmplx): TCmplx;
var p, pw: Integer;
    z: TCmplx;
begin
  p := Min(aA.Re.BinDigitCount, aA.Im.BinDigitCount);
  pw := Max(InverseWorkPrecision(aA, p), ReciprocalInversePrecision(aA.Re, p));
  z := RoundCmplx(aA, pw).Reciprocal;
  Result := RoundCmplx(CmplxArcCos(z), p);
  // Avoid a subtraction residual in the exact real component on the cuts.
  if aA.Im.IsZeroQ and (aA.Re.Abs < 1) then begin
    if aA.Re.Signum > 0 then
      Result.Re := TReal.Zero(p)
    else
      Result.Re := EvalPi(p);
  end;
end;

initialization
  g_PiLock := TCriticalSection.Create;
  g_ELock := TCriticalSection.Create;

finalization
  g_ELock.Free;
  g_PiLock.Free;

end.
