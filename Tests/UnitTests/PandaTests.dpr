program PandaTests;
{

  Delphi DUnit Test Project
  -------------------------
  This project contains the DUnit test framework and the GUI/Console test runners.
  Add "CONSOLE_TESTRUNNER" to the conditional defines entry in the project options
  to use the console test runner.  Otherwise the GUI test runner will be used by
  default.

}

{$IFDEF CONSOLE_TESTRUNNER}
{$APPTYPE CONSOLE}
{$ENDIF}

uses
  DUnitTestRunner,
  panda.Arithmetic in '..\..\panda.Arithmetic.pas',
  panda.Arrays in '..\..\panda.Arrays.pas',
  panda.ArrManip in '..\..\panda.ArrManip.pas',
  panda.cvArithmetic in '..\..\panda.cvArithmetic.pas',
  panda.cvMath in '..\..\panda.cvMath.pas',
  panda.DynArrayUtils in '..\..\panda.DynArrayUtils.pas',
  panda.Formatter in '..\..\panda.Formatter.pas',
  panda.Intfs in '..\..\panda.Intfs.pas',
  panda.Math in '..\..\panda.Math.pas',
  pandalib in '..\..\pandalib.pas',
  panda.consts in '..\..\panda.consts.pas',
  panda.Tests.NDATestCase in '..\panda.Tests.NDATestCase.pas',
  panda.Utils.StopWatch in '..\..\Utils\panda.Utils.StopWatch.pas',
  panda.cvCvt in '..\..\panda.cvCvt.pas',
  panda.vCvt in '..\..\panda.vCvt.pas',
  panda.Conv in '..\..\panda.Conv.pas',
  panda.BLASInit in '..\..\panda.BLASInit.pas',
  panda.MAT4io in '..\..\panda.MAT4io.pas',
  panda.Nums in '..\..\panda.Nums.pas',
  panda.Poly in '..\..\panda.Poly.pas',
  panda.NumsLowLvl in '..\..\panda.NumsLowLvl.pas',
  panda.NumsQP in '..\..\panda.NumsQP.pas',
  panda.fft in '..\..\panda.fft.pas',
  panda.Tests.Arithmetic in 'panda.Tests.Arithmetic.pas',
  panda.Tests.Arrays in 'panda.Tests.Arrays.pas',
  panda.Tests.ArrCmp in 'panda.Tests.ArrCmp.pas',
  panda.Tests.ArrManip in 'panda.Tests.ArrManip.pas',
  panda.Tests.Conv in 'panda.Tests.Conv.pas',
  panda.Tests.cvArithmetic in 'panda.Tests.cvArithmetic.pas',
  panda.Tests.cvCmp in 'panda.Tests.cvCmp.pas',
  panda.Tests.cvCvt in 'panda.Tests.cvCvt.pas',
  panda.Tests.cvMath in 'panda.Tests.cvMath.pas',
  panda.Tests.DynArrayUtils in 'panda.Tests.DynArrayUtils.pas',
  panda.Tests.fft in 'panda.Tests.fft.pas',
  panda.Tests.Formatter in 'panda.Tests.Formatter.pas',
  panda.Tests.Hashes in 'panda.Tests.Hashes.pas',
  panda.Tests.IntFactor in 'panda.Tests.IntFactor.pas',
  panda.Tests.MAT4io in 'panda.Tests.MAT4io.pas',
  panda.Tests.Math in 'panda.Tests.Math.pas',
  panda.Tests.Nums in 'panda.Tests.Nums.pas',
  panda.Tests.NumsAP in 'panda.Tests.NumsAP.pas',
  panda.Tests.NumsMathAP in 'panda.Tests.NumsMathAP.pas',
  panda.Tests.NumsQP in 'panda.Tests.NumsQP.pas',
  panda.Tests.Poly in 'panda.Tests.Poly.pas',
  panda.NumsAP in '..\..\panda.NumsAP.pas',
  panda.NumsMathAP in '..\..\panda.NumsMathAP.pas',
  panda.Tests.SpecialFunctions in 'panda.Tests.SpecialFunctions.pas',
  panda.SpecialFunctions in '..\..\panda.SpecialFunctions.pas',
  panda.Hashes in '..\..\panda.Hashes.pas',
  panda.Tests.NumsMath in 'panda.Tests.NumsMath.pas',
  panda.NumsMath in '..\..\panda.NumsMath.pas';

{$R *.RES}

begin
{$ifdef MSWINDOWS}
{$WARN SYMBOL_PLATFORM OFF}
  if DebugHook <> 0 then ReportMemoryLeaksOnShutDown := True;
{$endif}

  DUnitTestRunner.RunRegisteredTests;
end.

