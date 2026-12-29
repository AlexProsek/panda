unit panda.SpecialFunctions;

interface

uses
    SysUtils
  ;

/// <summary>
///   Calculates value of modified Bessels function order 0
/// </summary>
function Bessel0(const arg: Double): Double;

/// <summary>
///   Returns Ln(Gamma(x)) for x > 0
/// </summary>
function GammaLn(const aX: Single): Single; overload;
function GammaLn(const aX: Double): Double; overload;

/// <summary>
///   Returns Beta(a,b) for positive arguments through GammaLn.
///   Uses the migrated formula; ordinary floating-point range limits apply.
/// </summary>
function Beta(const a, b: Double): Double;

/// <summary>
///   Modified Bessel I of integer order at a finite real argument.
///   Negative orders use I[-n,x]=I[n,x]; negative arguments use integer parity.
///   Overflow follows Exp; underflow returns zero. Scalar calls allocate no arrays.
/// </summary>
function BesselI(aOrder: Integer; const aX: Double): Double; overload;
function BesselI(aOrder: Integer; const aX: Single): Single; overload;

/// <summary>
///   Allocates independent values Exp(-aX)*I[n,aX], n=0..aMaxOrder.
///   Requires aMaxOrder >= 0 and finite aX >= 0. Uses O(aMaxOrder) storage and
///   stable scaled evaluation, including arguments where unscaled I overflows.
/// </summary>
procedure BesselIScaledSequence(aMaxOrder: Integer; const aX: Double;
  out aValues: TArray<Double>);


implementation

uses
    Math
  ;

function Bessel0(const arg: Double): Double;
var y: Double;
    ax: Double;
begin
  if (Abs(arg) < 3.75) then begin
    y := arg / 3.75;
    y := y * y;
    Result := 1.0 + y *
      (3.5156229 + y * (3.0899424 + y * (1.2067492 + y * (0.2659732 + y *
      (0.360768E-1 + y * 0.45813E-2)))));
  end else begin
    ax := Abs(arg);
    y := 3.75 / ax;
    Result := (Exp(ax) / Sqrt(ax)) *
      (0.39894228 + y * (0.1328592E-1 + y * (0.225319E-2 + y * (-0.157565E-2 + y
      * (0.916281E-2 + y * (-0.2057706E-1 + y * (0.2635537E-1 + y *
      (-0.1647633E-1 + y * 0.392377E-2))))))));
  end;
end;

function GammaLn(const aX: Single): Single;
var x, y, tmp, ser: Double;
    j: Integer;
const
  cof: array[0..5] of Double = (76.18009172947146,-86.50532032941677,
    24.01409824083091,-1.231739572450155,
    0.1208650973866179e-2,-0.5395239384953e-5);
begin
  Assert(aX > 0);
  x := aX;
  y := aX;
  tmp := x + 5.5;
  tmp := tmp - (x + 0.5) * Ln(tmp);
  ser := 1.000000000190015;
  for j := 0 to 5 do begin
    y := y + 1;
    ser := ser + cof[j]/y;
  end;
  Result := -tmp + Ln(2.5066282746310005 * ser / x);
end;

function GammaLn(const aX: Double): Double;
var x, y, tmp, ser: Double;
    j: Integer;
const
  cof: array[0..13] of Double = (
    57.1562356658629235, -59.5979603554754912, 14.1360979747417471,
    -0.491913816097620199, 0.339946499848118887e-4, 0.465236289270485756e-4,
    -0.983744753048795646e-4, 0.158088703224912494e-3, -0.210264441724104883e-3,
    0.217439618115212643e-3, -0.164318106536763890e-3, 0.844182239838527433e-4,
    -0.261908384015814087e-4, 0.368991826595316234e-5
  );
begin
  Assert(aX > 0);
  x := aX;
  y := aX;
  tmp := x + 5.2421875000000000; // Rational 671/128
  tmp := (x + 0.5) * Ln(tmp) - tmp;
  ser := 0.99999999999999709;
  for j := 0 to 13 do begin
    y := y + 1;
    ser := ser + cof[j]/y;
  end;
  Result := tmp + Ln(2.5066282746310005 * ser / x);
end;


function Beta(const a, b: Double): Double;
begin
  Result := Exp(GammaLn(a) + GammaLn(b) - GammaLn(a + b));
end;

// The asymptotic expansion is used only when x is large relative to order^2.
// Its terms initially decrease; stop before the divergent tail can contribute.
function BesselScaledAsymptotic(const aOrder, aX: Double): Double;
var term, sum, previous, oddValue, mu: Double;
    k: Integer;
begin
  mu := 4 * aOrder * aOrder;
  term := 1;
  sum := 1;
  k := 1;
  repeat
    previous := Abs(term);
    oddValue := 2.0 * k - 1;
    term := term * ((oddValue * oddValue - mu) / aX) / (8 * k);
    if Abs(term) > previous then break;
    sum := sum + term;
    Inc(k);
  until Abs(term) <= Abs(sum) * 1E-17;
  Result := (sum / Sqrt(aX)) / Sqrt(2 * Pi);
end;

function BesselScaledZero(const aX: Double): Double;
var term, sum, quarterSquare: Double;
    k: Integer;
begin
  if aX > 50 then exit(BesselScaledAsymptotic(0, aX));
  quarterSquare := Sqr(aX * 0.5);
  term := 1;
  sum := 1;
  k := 1;
  repeat
    term := term * quarterSquare / (1.0 * k * k);
    sum := sum + term;
    Inc(k);
  until term <= sum * 1E-17;
  Result := Exp(-aX) * sum;
end;

// q[k-1] = I[k,x]/I[k-1,x]. Starting sufficiently far into the tail
// makes the backward continued fraction stable without large Bessel values.
function BesselRecurrenceDepth(aOrder: Int64; const aX: Double): Int64;
begin
  Result := aOrder + Ceil(8 * Sqrt(aX)) + 32;
end;

procedure BesselIScaledSequence(aMaxOrder: Integer; const aX: Double;
  out aValues: TArray<Double>);
var k, depth: Int64;
    ratio, indexValue: Double;
begin
  Assert((aMaxOrder >= 0) and (not IsNan(aX) and not IsInfinite(aX)) and (aX >= 0));
  SetLength(aValues, aMaxOrder + 1);
  if aX = 0 then begin
    aValues[0] := 1;
    exit;
  end;

  // Here every requested order admits the rapidly convergent asymptotic form.
  ratio := aMaxOrder;
  if aX > Max(50.0, 2 * Sqr(ratio)) then begin
    k := 0;
    while k <= aMaxOrder do begin
      aValues[k] := BesselScaledAsymptotic(k, aX);
      Inc(k);
    end;
    exit;
  end;

  depth := BesselRecurrenceDepth(aMaxOrder, aX);
  ratio := 0;
  k := depth;
  while k > 0 do begin
    indexValue := k;
    ratio := aX / (2 * indexValue + aX * ratio);
    if k <= aMaxOrder then aValues[k] := ratio;
    Dec(k);
  end;
  aValues[0] := BesselScaledZero(aX);
  k := 1;
  while k <= aMaxOrder do begin
    aValues[k] := aValues[k - 1] * aValues[k];
    Inc(k);
  end;
end;

function BesselI(aOrder: Integer; const aX: Double): Double;
var n, k: Int64;
    magnitude, ratio, relative, scaled, exponentValue, leading, term, sum,
    logRelative, correction, addend, nextSum, orderValue, indexValue: Double;
begin
  Assert((not IsNan(aX) and not IsInfinite(aX)));
  n := Abs(Int64(aOrder));
  orderValue := n;
  magnitude := Abs(aX);
  if magnitude = 0 then begin
    if n = 0 then Result := 1 else Result := 0;
    exit;
  end;
  if n > magnitude then begin
    leading := n * (Ln(magnitude) - Ln(2)) - GammaLn(orderValue + 1);
    // The series is bounded above by its leading term times exp(x^2/(4(n+1))).
    // This also resolves enormous integer orders without a long recurrence.
    if leading + Sqr(magnitude * 0.5) / (orderValue + 1) < -746 then begin
      Result := 0;
      exit;
    end;
  end;

  if magnitude <= 50 then begin
    // Evaluate the leading term in logarithmic form to avoid n! overflow.
    if n = 0 then leading := 1
    else leading := Exp(n * (Ln(magnitude) - Ln(2)) - GammaLn(orderValue + 1));
    term := 1;
    sum := 1;
    k := 1;
    repeat
      indexValue := k;
      term := term * (magnitude * 0.5) * (magnitude * 0.5) /
        (indexValue * (orderValue + k));
      sum := sum + term;
      Inc(k);
    until term <= sum * 1E-17;
    Result := leading * sum;
  end else begin
    if magnitude > Max(50.0, 2 * Sqr(orderValue)) then
      scaled := BesselScaledAsymptotic(n, magnitude)
    else begin
      ratio := 0;
      relative := 1;
      k := BesselRecurrenceDepth(n, magnitude);
      while k > 0 do begin
        indexValue := k;
        ratio := magnitude / (2 * indexValue + magnitude * ratio);
        if k <= n then relative := relative * ratio;
        Dec(k);
      end;
      if relative < 1E-280 then begin
        // Scaled I can underflow while the unscaled answer is representable.
        // Repeat this rare path in logarithms, keeping the ordinary path cheap.
        ratio := 0;
        logRelative := 0;
        correction := 0;
        k := BesselRecurrenceDepth(n, magnitude);
        while k > 0 do begin
          indexValue := k;
          ratio := magnitude / (2 * indexValue + magnitude * ratio);
          if k <= n then begin
            addend := Ln(ratio) - correction;
            nextSum := logRelative + addend;
            correction := (nextSum - logRelative) - addend;
            logRelative := nextSum;
          end;
          Dec(k);
        end;
        Result := Exp((magnitude + logRelative) + Ln(BesselScaledZero(magnitude)));
        if (aX < 0) and Odd(n) then Result := -Result;
        exit;
      end;
      scaled := BesselScaledZero(magnitude) * relative;
    end;
    if scaled = 0 then Result := 0
    else begin
      exponentValue := magnitude + Ln(scaled);
      Result := Exp(exponentValue);
    end;
  end;
  if (aX < 0) and Odd(n) then Result := -Result;
end;

function BesselI(aOrder: Integer; const aX: Single): Single;
var x: Double;
begin
  x := aX;
  Result := BesselI(aOrder, x);
end;

end.
