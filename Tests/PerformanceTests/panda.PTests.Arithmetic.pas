unit panda.PTests.Arithmetic;

interface

uses
    TestFramework
  , panda.Tests.NDATestCase
  , panda.Arithmetic
  , panda.Intfs
  , panda.Arrays
  , panda.Nums
  , System.Diagnostics
  ;

type
  TTensorArithTests = class(TNDAPerformanceTestCase)
  published
    procedure CmplxDivWithStrides;
  end;

  TMixedTensorArithTests = class(TNDATestCase)
  published
    procedure MixedScalars;
  end;

implementation

procedure TTensorArithTests.CmplxDivWithStrides;
var a, b: INDArray<TCmplx128>;
    ta, tb: TTensorC128;
const N = 1000000;
begin
  a := TNDAUt.Full<TCmplx128>([2*N], 1);
  b := TNDAUt.Full<TCmplx128>([2*N], 2);
  ta := a[[NDIAll(2)]];
  tb := b[[NDIAll(2)]];

  SWStart;
  DoTestLoop(procedure begin ta / tb end, 20);
  SWStop;
end;

procedure TMixedTensorArithTests.MixedScalars;
const Sizes: array[0..2] of Integer = (32,65536,1048576);
      Steps: array[0..2] of Integer = (1,2,-2);
var base: INDArray<TCmplx128>;
    A, R: TTensorC128;
    scalar: Double;
    clock: TStopwatch;
    N, step, operation, repeats, I: Integer;
    expected: TCmplx128;
begin
  scalar := 3;
  Writeln('mixed,size,step,operation,repeats,milliseconds');
  for N in Sizes do begin
    base := TNDAUt.Full<TCmplx128>([2*N], Cmplx128(3,6));
    repeats := 16777216 div N;
    for step in Steps do begin
      case step of
        1: A := base[[NDISpan(0,N-1)]];
        2: A := base[[NDISpan(0,2*(N-1),2)]];
       -2: A := base[[NDISpan(2*(N-1),0,-2)]];
      end;
      for operation := 0 to 7 do begin
        clock := TStopwatch.StartNew;
        for I := 1 to repeats do
          case operation of
            0: R := A + scalar;
            1: R := scalar + A;
            2: R := A - scalar;
            3: R := scalar - A;
            4: R := A * scalar;
            5: R := scalar * A;
            6: R := A / scalar;
            7: R := scalar / A;
          end;
        clock.Stop;

        case operation of
          0,1: expected := Cmplx128(6,6);
          2: expected := Cmplx128(0,6);
          3: expected := Cmplx128(0,-6);
          4,5: expected := Cmplx128(9,18);
          6: expected := Cmplx128(1,2);
          7: expected := Cmplx128(0.2,-0.4);
        end;
        CheckEquals(expected, R.NDA.GetItem([0]), 1e-12);
        Writeln('mixed,', N, ',', step, ',', operation, ',', repeats, ',',
          clock.Elapsed.TotalMilliseconds:0:3);
      end;
    end;
  end;
end;

initialization

  RegisterTest(TTensorArithTests.Suite);
  RegisterTest(TMixedTensorArithTests.Suite);

end.
