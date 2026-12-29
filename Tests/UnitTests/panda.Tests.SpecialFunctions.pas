unit panda.Tests.SpecialFunctions;

interface

uses
    panda.Tests.NDATestCase
  ;

type
  TSpecialFunctionTests = class(TNDATestCase)
  private
    procedure CheckRelative(aExpected, aActual: Double; aTolerance: Double = 1E-13);
  published
    procedure ReferenceGrid;
    procedure LegacyFunctions;
    procedure BesselOrigin;
    procedure BesselTinyArgument;
    procedure BesselReferences;
    procedure BesselParity;
    procedure BesselSingle;
    procedure BesselScaledUnderflow;
    procedure ScaledReferences;
    procedure ScaledOrigin;
    procedure ScaledLargeArgument;
    procedure ScaledSequenceStorage;
  end;

implementation

uses
    SysUtils
  , Math
  , panda.SpecialFunctions
  ;

{$I panda.Tests.SpecialFunctions.Refs.inc}

procedure TSpecialFunctionTests.ReferenceGrid;
var i: Integer;
    values: TArray<Double>;
begin
  i := 0;
  while i <= High(cBesselReferences) do begin
    BesselIScaledSequence(cBesselReferences[i].Order, cBesselReferences[i].X, values);

    CheckEquals(cBesselReferences[i].Scaled, values[cBesselReferences[i].Order],
      cBesselReferences[i].Scaled * 1E-13,
      'Scaled order=' + IntToStr(cBesselReferences[i].Order) + ' x=' + FloatToStr(cBesselReferences[i].X));
    if cBesselReferences[i].X < 710 then
      CheckEquals(cBesselReferences[i].Value,
        BesselI(cBesselReferences[i].Order, cBesselReferences[i].X),
        cBesselReferences[i].Value * 1E-13,
        'Scalar order=' + IntToStr(cBesselReferences[i].Order) + ' x=' + FloatToStr(cBesselReferences[i].X));
    Inc(i);
  end;
end;

procedure TSpecialFunctionTests.CheckRelative(aExpected, aActual, aTolerance: Double);
begin
  CheckEquals(aExpected, aActual, Max(1E-300, Abs(aExpected) * aTolerance));
end;

procedure TSpecialFunctionTests.LegacyFunctions;
begin
  CheckRelative(1.2660658480342601, Bessel0(1));

  CheckEquals(0.0, GammaLn(Double(1.0)), 1E-14);

  CheckEquals(0.5723649429247001, GammaLn(Double(0.5)), 1E-14);

  CheckEquals(0.5723649429247001, GammaLn(Single(0.5)), 1E-6);

  CheckEquals(1 / 12, Beta(2, 3), 1E-14);
end;

procedure TSpecialFunctionTests.BesselOrigin;
begin
  CheckEquals(1.0, BesselI(0, Double(0.0)), 0);

  CheckEquals(0.0, BesselI(1, Double(0.0)), 0);

  CheckEquals(0.0, BesselI(10, Double(0.0)), 0);
end;

procedure TSpecialFunctionTests.BesselReferences;
begin
  CheckRelative(1.2660658777520083356, BesselI(0, Double(1.0)));

  CheckRelative(0.5651591039924850272, BesselI(1, Double(1.0)));

  CheckRelative(0.13574766976703828118, BesselI(2, Double(1.0)));

  CheckRelative(2.7529480398368736252E-10, BesselI(10, Double(1.0)));

  CheckRelative(2815.7166284662544715, BesselI(0, Double(10.0)));

  CheckRelative(1.0737517071310738235E42, BesselI(0, Double(100.0)));

  CheckRelative(1.0683693903381624812E42, BesselI(1, Double(100.0)));
end;

procedure TSpecialFunctionTests.BesselTinyArgument;
var values: TArray<Double>;
begin
  CheckEquals(1.0, BesselI(0, Double(1E-300)), 0);

  CheckEquals(5E-301, BesselI(1, Double(1E-300)), 1E-313);

  BesselIScaledSequence(2, 1E-300, values);

  CheckEquals(1.0, values[0], 0);
  CheckEquals(5E-301, values[1], 1E-313);
  CheckEquals(0.0, values[2], 0);
end;

procedure TSpecialFunctionTests.BesselParity;
begin
  CheckRelative(BesselI(3, Double(2.0)), BesselI(-3, Double(2.0)));

  CheckRelative(-BesselI(3, Double(2.0)), BesselI(3, Double(-2.0)));

  CheckRelative(BesselI(2, Double(2.0)), BesselI(2, Double(-2.0)));
end;

procedure TSpecialFunctionTests.BesselSingle;
begin
  CheckRelative(1.2660658777520083356, BesselI(0, Single(1.0)), 1E-6);

  CheckRelative(0.13574766976703828118, BesselI(2, Single(1.0)), 1E-6);
end;

procedure TSpecialFunctionTests.ScaledReferences;
var values: TArray<Double>;
begin
  BesselIScaledSequence(10, 1, values);

  CheckEquals(11, Length(values));
  CheckRelative(0.46575960759364043650, values[0]);
  CheckRelative(0.20791041534970844887, values[1]);
  CheckRelative(0.049938776894223538763, values[2]);
  CheckRelative(1.0127529864692066036E-10, values[10]);
end;

procedure TSpecialFunctionTests.BesselScaledUnderflow;
begin
  CheckRelative(4.6745252365944256010E-144, BesselI(1000, Double(500.0)));

  CheckEquals(0.0, BesselI(Low(Integer), Double(1.0)), 0);

  CheckEquals(0.0, BesselI(200, Double(1.0)), 0);
end;

procedure TSpecialFunctionTests.ScaledOrigin;
var values: TArray<Double>;
begin
  BesselIScaledSequence(2, 0, values);

  CheckEquals(1.0, values[0], 0);
  CheckEquals(0.0, values[1], 0);
  CheckEquals(0.0, values[2], 0);
end;

procedure TSpecialFunctionTests.ScaledLargeArgument;
var values: TArray<Double>;
begin
  BesselIScaledSequence(10, 1000, values);

  CheckRelative(0.012617240455891256586, values[0]);
  CheckRelative(0.012610930256928629470, values[1]);
  CheckRelative(0.012001595024124219136, values[10]);

  BesselIScaledSequence(40, 1000, values);

  CheckRelative(0.012617240455891256586, values[0]);
  CheckRelative(0.012001595024124219136, values[10]);
end;

procedure TSpecialFunctionTests.ScaledSequenceStorage;
var first, second: TArray<Double>;
begin
  BesselIScaledSequence(2, 1, first);
  second := first;
  BesselIScaledSequence(2, 0, first);

  CheckRelative(0.46575960759364043650, second[0]);
  CheckEquals(1.0, first[0], 0);
end;

initialization
  RegisterTest(TSpecialFunctionTests.Suite);

end.
