unit panda.Filters.Tests.FilterKernels;

interface

uses
    panda.Tests.NDATestCase
  ;

type
  TFilterKernelTests = class(TNDATestCase)
  published
    procedure BesselRadiusOne;
    procedure BesselRadiusTwo;
    procedure SampledGaussian;
    procedure IdentityKernels;
    procedure SingleKernel;
    procedure LargeKernel;
    procedure WideSigma;
    procedure TinySigma;
  end;

implementation

{$POINTERMATH ON}

uses
    System.Math
  , panda.Intfs
  , panda.Filters.Kernels
  ;

procedure TFilterKernelTests.BesselRadiusOne;
var kernel: INDArray<Double>;
begin
  EvalGaussianKernel(1, 0.5, kernel);

  CheckEquals(3, kernel.Size);
  CheckEquals(0.09938048320860672, PDouble(kernel.Data)[0], 1E-14);
  CheckEquals(0.8012390335827866, PDouble(kernel.Data)[1], 1E-14);
  CheckEquals(PDouble(kernel.Data)[0], PDouble(kernel.Data)[2], 0);
end;

procedure TFilterKernelTests.BesselRadiusTwo;
var kernel: INDArray<Double>;
begin
  EvalGaussianKernel(2, 1, kernel);

  CheckEquals(0.050882235711700934, PDouble(kernel.Data)[0], 1E-14);
  CheckEquals(0.21183832321622498, PDouble(kernel.Data)[1], 1E-14);
  CheckEquals(0.4745588821441497, PDouble(kernel.Data)[2], 1E-14);
end;

procedure TFilterKernelTests.SampledGaussian;
var kernel: INDArray<Double>;
begin
  EvalGaussianKernel(1, 0.5, kernel, gkmGaussian);

  CheckEquals(0.10650697891920075, PDouble(kernel.Data)[0], 1E-14);
  CheckEquals(0.7869860421615985, PDouble(kernel.Data)[1], 1E-14);
  CheckEquals(PDouble(kernel.Data)[0], PDouble(kernel.Data)[2], 0);
end;

procedure TFilterKernelTests.IdentityKernels;
var kernel: INDArray<Double>;
begin
  EvalGaussianKernel(0, 0, kernel);

  CheckEquals(1, kernel.Size);
  CheckEquals(1.0, PDouble(kernel.Data)^, 0);

  EvalGaussianKernel(2, 0, kernel);

  CheckEquals(0.0, PDouble(kernel.Data)[0], 0);
  CheckEquals(1.0, PDouble(kernel.Data)[2], 0);
  CheckEquals(0.0, PDouble(kernel.Data)[4], 0);
end;

procedure TFilterKernelTests.SingleKernel;
var kernel: INDArray<Single>;
begin
  EvalGaussianKernel(1, 0.5, kernel);

  CheckEquals(0.8012390335827866, PSingle(kernel.Data)[1], 1E-6);
end;

procedure TFilterKernelTests.LargeKernel;
var kernel: INDArray<Double>;
    i: Integer;
    sum: Double;
begin
  EvalGaussianKernel(1000, 500, kernel);
  sum := 0;
  i := 0;
  while i < kernel.Size do begin
    sum := sum + PDouble(kernel.Data)[i];
    CheckTrue(PDouble(kernel.Data)[i] >= 0);
    CheckEquals(PDouble(kernel.Data)[i], PDouble(kernel.Data)[kernel.Size - i - 1], 0);
    Inc(i);
  end;

  CheckEquals(1.0, sum, 1E-14);
end;

procedure TFilterKernelTests.WideSigma;
var kernel: INDArray<Double>;
begin
  EvalGaussianKernel(1, 1E200, kernel);

  CheckEquals(1 / 3, PDouble(kernel.Data)[0], 1E-14);
  CheckEquals(1 / 3, PDouble(kernel.Data)[1], 1E-14);
end;

procedure TFilterKernelTests.TinySigma;
var kernel: INDArray<Double>;
begin
  EvalGaussianKernel(1, 1E-300, kernel, gkmGaussian);

  CheckEquals(0.0, PDouble(kernel.Data)[0], 0);
  CheckEquals(1.0, PDouble(kernel.Data)[1], 0);
  CheckEquals(0.0, PDouble(kernel.Data)[2], 0);

  EvalGaussianKernel(1, 1E-300, kernel);

  CheckEquals(1.0, PDouble(kernel.Data)[1], 0);
end;

initialization
  RegisterTest(TFilterKernelTests.Suite);

end.
