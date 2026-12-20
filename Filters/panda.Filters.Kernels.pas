unit panda.Filters.Kernels;

interface

uses
    panda.Intfs
  ;

type
  TGaussianKernelMethod = (gkmBessel, gkmGaussian);

/// <summary>Allocates independent normalized coefficients for offsets
/// -aRadius..aRadius. Requires nonnegative radius and finite nonnegative sigma.
/// Zero sigma gives a centered identity kernel. Bessel uses the discrete heat
/// kernel; Gaussian samples the continuous Gaussian. O(aRadius) storage.</summary>
procedure EvalGaussianKernel(aRadius: Integer; const aSigma: Double;
  out aKernel: INDArray<Double>; aMethod: TGaussianKernelMethod = gkmBessel); overload;
procedure EvalGaussianKernel(aRadius: Integer; const aSigma: Double;
  out aKernel: INDArray<Single>; aMethod: TGaussianKernelMethod = gkmBessel); overload;

implementation

{$POINTERMATH ON}

uses
    System.Math
  , panda.Arrays
  , panda.SpecialFunctions
  ;

procedure EvalGaussianKernel(aRadius: Integer; const aSigma: Double;
  out aKernel: INDArray<Double>; aMethod: TGaussianKernelMethod);
var coefficients: TArray<Double>;
    p: PDouble;
    j: Integer;
    sum, v, t: Double;
begin
  Assert((aRadius >= 0) and (aRadius <= (MaxInt - 1) div 2));
  Assert((not IsNan(aSigma) and not IsInfinite(aSigma)) and (aSigma >= 0));
  aKernel := TNDAUt.Empty<Double>([2 * aRadius + 1]);
  p := PDouble(aKernel.Data);
  if (aRadius = 0) or (aSigma = 0) then begin
    j := 0;
    while j <= 2 * aRadius do begin
      p[j] := 0;
      Inc(j);
    end;
    p[aRadius] := 1;
    exit;
  end;

  // At this scale all supported offsets have equal weights to Double precision.
  // This also avoids squaring an enormous, otherwise valid finite sigma.
  if aSigma > Max(1, aRadius) * 1E8 then begin
    v := 1 / (2 * Double(aRadius) + 1);
    j := 0;
    while j <= 2 * aRadius do begin
      p[j] := v;
      Inc(j);
    end;
    exit;
  end;

  if aMethod = gkmBessel then begin
    t := aSigma * aSigma;
    if t = 0 then begin
      EvalGaussianKernel(aRadius, 0.0, aKernel, aMethod);
      exit;
    end;
    BesselIScaledSequence(aRadius, t, coefficients);
  end else begin
    SetLength(coefficients, aRadius + 1);
    coefficients[0] := 1;
    j := 1;
    while j <= aRadius do begin
      // exp(-t^2/2) is already below the Double range here.
      if aSigma < j / 40 then coefficients[j] := 0
      else begin
        t := j / aSigma;
        coefficients[j] := Exp(-0.5 * t * t);
      end;
      Inc(j);
    end;
  end;

  sum := coefficients[0];
  j := 1;
  while j <= aRadius do begin
    sum := sum + 2 * coefficients[j];
    Inc(j);
  end;
  p[aRadius] := coefficients[0] / sum;
  j := 1;
  while j <= aRadius do begin
    v := coefficients[j] / sum;
    p[aRadius - j] := v;
    p[aRadius + j] := v;
    Inc(j);
  end;
end;

procedure EvalGaussianKernel(aRadius: Integer; const aSigma: Double;
  out aKernel: INDArray<Single>; aMethod: TGaussianKernelMethod);
var kernel: INDArray<Double>;
begin
  EvalGaussianKernel(aRadius, aSigma, kernel, aMethod);
  aKernel := TNDAUt.AsType<Single>(kernel);
end;

end.
