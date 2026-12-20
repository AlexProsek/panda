unit panda.ImgProc.Tests.HDR;

interface

uses
    TestFramework
  , System.SysUtils
  , panda.Intfs
  , panda.Arrays
  , panda.ArrManip
  , panda.ImgProc.Types
  , panda.ImgProc.Images
  , panda.ImgProc.HDR
  , panda.LinAlg.Base
  , panda.Tests.NDATestCase
  ;

type
  THDRTests = class(TNDATestCase)
  protected const
    sTol = 1e-5;
  protected
    function ResponseSamples: TArray<TArray<Byte>>;
    function ResponseExposures: TArray<Double>;
    procedure CheckLinearResponse(const aCurve: TArray<Single>);
    procedure CheckSolverFailure(aInit: TLinearSolverInitStatus;
      aSolve: TLinearSolverSolveStatus; aException: ExceptClass;
      const aMessage: string; aRaiseInit: Boolean = False;
      aRaiseSolve: Boolean = False);
  published
    procedure DebevecLinearResponse;
    procedure DebevecRankDeficient;
    procedure DebevecInjectedCholesky;
    procedure DebevecInjectedRefinement;
    procedure DebevecSolverOwnershipAndReuse;
    procedure DebevecInjectedSingular;
    procedure DebevecInjectedInvalidInitialization;
    procedure DebevecInjectedNonconvergence;
    procedure DebevecInjectedNumericalSolve;
    procedure DebevecInitializationException;
    procedure DebevecSolveException;
    procedure DebevecCallbackException;
    procedure LowLvlRMCombine3_2;
    procedure LowLvlRMCombine3_4;
    procedure LowLvlRMCombine3_10;
    procedure LowLvlRMCombine_2;
    procedure LowLvlRMCombine_4;
    procedure LowLvlRMCombine_10;
  end;

implementation

uses
    panda.LinAlg.CholeskyF64
  , panda.LinAlg.RefineF64
  ;

{$region 'THDRBackend'}

type
  THDRBackend = class(TCholeskyDecompositionF64)
  public
    class var DestroyCount: Integer;
    var InitCount, SolveCount: Integer;
    InitStatus: TLinearSolverInitStatus;
    SolveStatus: TLinearSolverSolveStatus;
    RaiseInit, RaiseSolve: Boolean;
    destructor Destroy; override;
    function InitializeWithoutCopy(const aA: INDArray<Double>): TLinearSolverInitStatus; overload; override;
    function Solve(const aB: INDArray<Double>; out aRes: INDArray<Double>): TLinearSolverSolveStatus; overload; override;
  end;

destructor THDRBackend.Destroy;
begin
  Inc(DestroyCount);
  inherited;
end;

function THDRBackend.InitializeWithoutCopy(
  const aA: INDArray<Double>): TLinearSolverInitStatus;
begin
  Inc(InitCount);
  if RaiseInit then raise EAbort.Create('HDR initialization exception');
  if InitStatus = lsisInitialized then
    Result := inherited InitializeWithoutCopy(aA)
  else begin
    Reset;
    Result := InitStatus;
  end;
end;

function THDRBackend.Solve(const aB: INDArray<Double>;
  out aRes: INDArray<Double>): TLinearSolverSolveStatus;
begin
  Inc(SolveCount);
  if RaiseSolve then raise EAbort.Create('HDR solve exception');
  if SolveStatus = lsssSolved then
    Result := inherited Solve(aB, aRes)
  else begin
    aRes := TNDAUt.AsArray<Double>([99]);
    Result := SolveStatus;
  end;
end;

function UniformWeight(const aValue: Double): Double;
begin
  Result := 1;
end;

function RaisingWeight(const aValue: Double): Double;
begin
  raise EAbort.Create('HDR callback exception');
end;

{$endregion}

{$region 'THDRTests'}

function THDRTests.ResponseSamples: TArray<TArray<Byte>>;
begin
  Result := TArray<TArray<Byte>>.Create(
    TArray<Byte>.Create(64, 192), TArray<Byte>.Create(96, 224));
end;

function THDRTests.ResponseExposures: TArray<Double>;
begin
  Result := TArray<Double>.Create(-1, 1);
end;

procedure THDRTests.CheckLinearResponse(const aCurve: TArray<Single>);
var I: Integer;
begin
  CheckEquals(256, Length(aCurve));
  CheckEquals(0, aCurve[128], sTol);
  for I := 0 to 255 do
    CheckEquals((I - 128) / 64, aCurve[I], sTol);
end;

procedure THDRTests.DebevecLinearResponse;
var samples: TArray<TArray<Byte>>;
    exposures: TArray<Double>;
    curve: TArray<Single>;
    I: Integer;
begin
  samples := TArray<TArray<Byte>>.Create(
    TArray<Byte>.Create(64, 192),
    TArray<Byte>.Create(96, 224)
  );
  exposures := TArray<Double>.Create(-1, 1);

  curve := DebevecResponseCurve(samples, exposures, 1, UniformWeight);

  CheckEquals(256, Length(curve));
  CheckEquals(0, curve[128], sTol);
  for I := 0 to 255 do
    CheckEquals((I - 128) / 64, curve[I], sTol);
  CheckEquals(64, samples[0, 0]);
  CheckEquals(192, samples[0, 1]);
  CheckEquals(96, samples[1, 0]);
  CheckEquals(224, samples[1, 1]);
  CheckEquals(-1, exposures[0], 0);
  CheckEquals(1, exposures[1], 0);
end;

procedure THDRTests.DebevecRankDeficient;
var samples: TArray<TArray<Byte>>;
    exposures: TArray<Double>;
begin
  samples := TArray<TArray<Byte>>.Create(
    TArray<Byte>.Create(64, 64), TArray<Byte>.Create(96, 96)
  );
  exposures := TArray<Double>.Create(-1, 1);

  ExpectedException := EInvalidOp;
  DebevecResponseCurve(samples, exposures, 1, UniformWeight);
end;

procedure THDRTests.DebevecInjectedCholesky;
var solver: TCholeskyDecompositionF64;
    samples: TArray<TArray<Byte>>;
    exposures: TArray<Double>;
    curve: TArray<Single>;
begin
  solver := TCholeskyDecompositionF64.Create;
  try
    samples := ResponseSamples;
    exposures := ResponseExposures;

    curve := DebevecResponseCurve(samples, exposures, 1, UniformWeight, solver);

    CheckLinearResponse(curve);
    CheckEquals(64, samples[0, 0]);
    CheckEquals(192, samples[0, 1]);
    CheckEquals(96, samples[1, 0]);
    CheckEquals(224, samples[1, 1]);
    CheckEquals(-1, exposures[0], 0);
    CheckEquals(1, exposures[1], 0);
  finally
    solver.Free;
  end;
end;

procedure THDRTests.DebevecInjectedRefinement;
var solver: TGaussRefineSolverF64;
    curve: TArray<Single>;
begin
  solver := TGaussRefineSolverF64.Create(
    TGaussRefineF64.Create(TCholeskyDecompositionF64.Create));
  try
    solver.Refiner.RelativeTolerance := 1e-12;
    solver.AcceptNonConvergedSolution := True;

    curve := DebevecResponseCurve(ResponseSamples, ResponseExposures,
      1, UniformWeight, solver);

    CheckLinearResponse(curve);
    CheckTrue(solver.Initialized);
    CheckEquals(1, Length(solver.LastResults));
    CheckTrue(solver.LastResults[0].Status in [grsConverged, grsStagnated, grsIterationLimit]);
  finally
    solver.Free;
  end;
end;

procedure THDRTests.DebevecSolverOwnershipAndReuse;
const PivotTolerance: Double = 1e-12;
var solver: THDRBackend;
    curve: TArray<Single>;
    b, X: INDArray<Double>;
    status: TLinearSolverSolveStatus;
begin
  THDRBackend.DestroyCount := 0;
  solver := THDRBackend.Create;
  try
    solver.PivotTolerance := PivotTolerance;
    solver.ToleranceFactor := 17;
    CheckTrue(solver.Initialize(TNDAUt.AsArray<Double>([[4]])) = lsisInitialized);

    curve := DebevecResponseCurve(ResponseSamples, ResponseExposures,
      1, UniformWeight, solver);

    CheckLinearResponse(curve);
    CheckEquals(0, THDRBackend.DestroyCount);
    CheckEquals(1, solver.InitCount);
    CheckEquals(1, solver.SolveCount);
    CheckEquals(PivotTolerance, solver.PivotTolerance, 0);
    CheckEquals(17, solver.ToleranceFactor, 0);

    b := TNDAUt.Full<Double>([258], 0);

    status := solver.Solve(b, X);

    CheckTrue(status = lsssSolved);
    CheckEquals(258, X.Shape[0]);
    CheckEquals(0, X.GetItem([128]), 0);
    CheckEquals(1, solver.InitCount);
    CheckEquals(2, solver.SolveCount);
  finally
    solver.Free;
  end;

  CheckEquals(1, THDRBackend.DestroyCount);
  CheckLinearResponse(curve);
end;

procedure THDRTests.CheckSolverFailure(aInit: TLinearSolverInitStatus;
  aSolve: TLinearSolverSolveStatus; aException: ExceptClass;
  const aMessage: string; aRaiseInit, aRaiseSolve: Boolean);
var solver: THDRBackend;
    raised: Boolean;
begin
  THDRBackend.DestroyCount := 0;
  solver := THDRBackend.Create;
  try
    solver.InitStatus := aInit;
    solver.SolveStatus := aSolve;
    solver.RaiseInit := aRaiseInit;
    solver.RaiseSolve := aRaiseSolve;
    raised := False;

    try
      DebevecResponseCurve(ResponseSamples, ResponseExposures,
        1, UniformWeight, solver);
    except
      on E: Exception do begin
        if not E.InheritsFrom(aException) then raise;
        CheckEquals(aMessage, E.Message);
        raised := True;
      end;
    end;

    CheckTrue(raised, 'Expected ' + aException.ClassName);
    CheckEquals(0, THDRBackend.DestroyCount);
    CheckEquals(1, solver.InitCount);
    if (aInit = lsisInitialized) and not aRaiseInit then
      CheckEquals(1, solver.SolveCount)
    else
      CheckEquals(0, solver.SolveCount);
  finally
    solver.Free;
  end;

  CheckEquals(1, THDRBackend.DestroyCount);
end;

procedure THDRTests.DebevecInjectedSingular;
begin
  CheckSolverFailure(lsisSingular, lsssSolved, EInvalidOp,
    'DebevecResponseCurve: numerically rank-deficient equations');
end;

procedure THDRTests.DebevecInjectedInvalidInitialization;
begin
  CheckSolverFailure(lsisInvalidInput, lsssSolved, EArgumentException,
    'DebevecResponseCurve: invalid least-squares input or solver settings');
end;

procedure THDRTests.DebevecInjectedNonconvergence;
begin
  CheckSolverFailure(lsisInitialized, lsssNotConverged, EInvalidOp,
    'DebevecResponseCurve: least-squares solver did not converge');
end;

procedure THDRTests.DebevecInjectedNumericalSolve;
begin
  CheckSolverFailure(lsisInitialized, lsssNumericalFailure, EInvalidOp,
    'DebevecResponseCurve: least-squares numerical failure');
end;

procedure THDRTests.DebevecInitializationException;
begin
  CheckSolverFailure(lsisInitialized, lsssSolved, EAbort,
    'HDR initialization exception', True);
end;

procedure THDRTests.DebevecSolveException;
begin
  CheckSolverFailure(lsisInitialized, lsssSolved, EAbort,
    'HDR solve exception', False, True);
end;

procedure THDRTests.DebevecCallbackException;
var solver: THDRBackend;
    raised: Boolean;
begin
  THDRBackend.DestroyCount := 0;
  solver := THDRBackend.Create;
  try
    raised := False;

    try
      DebevecResponseCurve(ResponseSamples, ResponseExposures,
        1, RaisingWeight, solver);
    except
      on E: EAbort do begin
        CheckEquals('HDR callback exception', E.Message);
        raised := True;
      end;
    end;

    CheckTrue(raised, 'Expected EAbort');
    CheckEquals(0, THDRBackend.DestroyCount);
    CheckEquals(0, solver.InitCount);
    CheckEquals(0, solver.SolveCount);
  finally
    solver.Free;
  end;

  CheckEquals(1, THDRBackend.DestroyCount);
end;

procedure THDRTests.LowLvlRMCombine3_2;
var src: TArray<PByte>;
    srcbuff: TArray<Byte>;
    dstbuff: TArray<Single>;
    g, logTs, w: TArray<Single>;
    I: Integer;
const Cnt = 2;
begin
  srcbuff := TArray<byte>.Create(1, 2, 3, 4, 5, 6);
  SetLength(dstbuff, Cnt);
  SetLength(src, 3);
  src[0] := @srcbuff[0];
  src[1] := @srcbuff[Cnt];
  src[2] := @srcbuff[2*Cnt];
  SetLength(g, 256);
  SetLength(w, 256);
  for I := 0 to High(g) do begin
    g[I] := I;
    w[I] := I/255;
  end;
  logTs := TArray<Single>.Create(1, 2, 4);

  _RMCombine3(src, PSingle(dstbuff), g, logTs, w, Cnt);

  CheckEquals([0.8888889, 1.83333337], dstbuff, sTol);
end;

procedure THDRTests.LowLvlRMCombine3_4;
var src: TArray<PByte>;
    srcbuff: TArray<Byte>;
    dstbuff: TArray<Single>;
    g, logTs, w: TArray<Single>;
    I: Integer;
const Cnt = 4;
begin
  srcbuff := TArray<byte>.Create(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12);
  SetLength(dstbuff, Cnt);
  SetLength(src, 3);
  src[0] := @srcbuff[0];
  src[1] := @srcbuff[Cnt];
  src[2] := @srcbuff[2*Cnt];
  SetLength(g, 256);
  SetLength(w, 256);
  for I := 0 to High(g) do begin
    g[I] := I;
    w[I] := I/255;
  end;
  logTs := TArray<Single>.Create(1, 2, 4);

  _RMCombine3(src, PSingle(dstbuff), g, logTs, w, Cnt);

  CheckEquals([4, 4.77777767, 5.61904764, 6.5], dstbuff, sTol);
end;

procedure THDRTests.LowLvlRMCombine3_10;
var src: TArray<PByte>;
    srcbuff: TArray<Byte>;
    dstbuff: TArray<Single>;
    g, logTs, w: TArray<Single>;
    I: Integer;
const Cnt = 10;
begin
  srcbuff := TArray<byte>.Create(
     1,  2,  3,  4,  5,  6,  7,  8,  9, 10,
    11, 12, 13, 14, 15, 16, 17, 18, 19, 20,
    21, 22, 23, 24, 25, 26, 27, 28, 29, 30
  );
  SetLength(dstbuff, Cnt);
  SetLength(src, 3);
  src[0] := @srcbuff[0];
  src[1] := @srcbuff[Cnt];
  src[2] := @srcbuff[2*Cnt];
  SetLength(g, 256);
  SetLength(w, 256);
  for I := 0 to High(g) do begin
    g[I] := I;
    w[I] := I/255;
  end;
  logTs := TArray<Single>.Create(1, 2, 4);

  _RMCombine3(src, PSingle(dstbuff), g, logTs, w, Cnt);

  CheckEquals([
    13.81818199, 14.38888931, 15.02564144, 15.71428585,
    16.44444466, 17.20833397, 18, 18.81481552, 19.649122238, 20.5
  ], dstbuff, sTol);
end;

procedure THDRTests.LowLvlRMCombine_2;
var src: TArray<PByte>;
    srcbuff: TArray<Byte>;
    dstbuff: TArray<Single>;
    g, logTs, w: TArray<Single>;
    I: Integer;
const Cnt = 2;
begin
  srcbuff := TArray<byte>.Create(1, 2, 3, 4, 5, 6);
  SetLength(dstbuff, Cnt);
  SetLength(src, 3);
  src[0] := @srcbuff[0];
  src[1] := @srcbuff[Cnt];
  src[2] := @srcbuff[2*Cnt];
  SetLength(g, 256);
  SetLength(w, 256);
  for I := 0 to High(g) do begin
    g[I] := I;
    w[I] := I/255;
  end;
  logTs := TArray<Single>.Create(1, 2, 4);

  _RMCombine(src, PSingle(dstbuff), g, logTs, w, Cnt);

  CheckEquals([0.8888889, 1.83333337], dstbuff, sTol);
end;

procedure THDRTests.LowLvlRMCombine_4;
var src: TArray<PByte>;
    srcbuff: TArray<Byte>;
    dstbuff: TArray<Single>;
    g, logTs, w: TArray<Single>;
    I: Integer;
const Cnt = 4;
begin
  srcbuff := TArray<byte>.Create(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12);
  SetLength(dstbuff, Cnt);
  SetLength(src, 3);
  src[0] := @srcbuff[0];
  src[1] := @srcbuff[Cnt];
  src[2] := @srcbuff[2*Cnt];
  SetLength(g, 256);
  SetLength(w, 256);
  for I := 0 to High(g) do begin
    g[I] := I;
    w[I] := I/255;
  end;
  logTs := TArray<Single>.Create(1, 2, 4);

  _RMCombine(src, PSingle(dstbuff), g, logTs, w, Cnt);

  CheckEquals([4, 4.77777767, 5.61904764, 6.5], dstbuff, sTol);
end;

procedure THDRTests.LowLvlRMCombine_10;
var src: TArray<PByte>;
    srcbuff: TArray<Byte>;
    dstbuff: TArray<Single>;
    g, logTs, w: TArray<Single>;
    I: Integer;
const Cnt = 10;
begin
  srcbuff := TArray<byte>.Create(
     1,  2,  3,  4,  5,  6,  7,  8,  9, 10,
    11, 12, 13, 14, 15, 16, 17, 18, 19, 20,
    21, 22, 23, 24, 25, 26, 27, 28, 29, 30
  );
  SetLength(dstbuff, Cnt);
  SetLength(src, 3);
  src[0] := @srcbuff[0];
  src[1] := @srcbuff[Cnt];
  src[2] := @srcbuff[2*Cnt];
  SetLength(g, 256);
  SetLength(w, 256);
  for I := 0 to High(g) do begin
    g[I] := I;
    w[I] := I/255;
  end;
  logTs := TArray<Single>.Create(1, 2, 4);

  _RMCombine(src, PSingle(dstbuff), g, logTs, w, Cnt);

  CheckEquals([
    13.81818199, 14.38888931, 15.02564144, 15.71428585,
    16.44444466, 17.20833397, 18, 18.81481552, 19.649122238, 20.5
  ], dstbuff, sTol);
end;

{$endregion}

initialization

  RegisterTest(THDRTests.Suite);

end.
