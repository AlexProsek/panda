{ Shared compile-time suite selection for the console and Lazarus runners. }
{$if not (defined(PANDA_TESTS_BASELINE) or defined(PANDA_TESTS_CORE) or defined(PANDA_TESTS_ARITHMETIC) or defined(PANDA_TESTS_NUMERIC))}
  {$define PANDA_TESTS_ALL}
{$endif}
{$ifdef PANDA_TESTS_ALL}
  {$define PANDA_TESTS_NUMERIC}
{$endif}
{$ifdef PANDA_TESTS_NUMERIC}
  {$define PANDA_TESTS_ARITHMETIC}
{$endif}
{$ifdef PANDA_TESTS_ARITHMETIC}
  {$define PANDA_TESTS_CORE}
{$endif}
  , panda.Tests.Arrays
  , panda.Tests.cvCvt
  , panda.Tests.cvMath
{$ifdef PANDA_TESTS_CORE}
  , panda.Tests.cvArithmetic
  , panda.Tests.cvCmp
  , panda.Tests.ArrManip
  , panda.Tests.DynArrayUtils
{$endif}
{$ifdef PANDA_TESTS_ARITHMETIC}
  , panda.Tests.Arithmetic
  , panda.Tests.TensorMath
  , panda.Tests.ArrCmp
  , panda.Tests.Conv
  , panda.Tests.Math
  , panda.Tests.Formatter
{$endif}
{$ifdef PANDA_TESTS_NUMERIC}
  , panda.Tests.Nums
  , panda.Tests.NumsQP
  , panda.Tests.NumsAP
  , panda.Tests.NumsMath
  , panda.Tests.NumsMathAP
  , panda.Tests.Hashes
  , panda.Tests.IntFactor
{$endif}
{$ifdef PANDA_TESTS_ALL}
  , panda.Tests.fft
  , panda.Tests.Poly
  , panda.Tests.SpecialFunctions
  , panda.Tests.MAT4io
{$endif}
