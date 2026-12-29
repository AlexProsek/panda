unit panda.Arithmetic;

interface

uses
    panda.Intfs
  , panda.Nums
  , panda.Consts
  , panda.Arrays
  , SysUtils
  , TypInfo
  ;

type
  TNDAArith = class(TNDAUt)
  public type
    TNDAEqComparer<T> = function (pA, pB: PByte; aAStep, aBStep, aCount: NativeInt; aTol: T): Boolean;
  protected
    class function iEqCmp(pA, pB: PByte; aAStep, aBStep, aCount: NativeInt; aTol: Integer): Boolean; static;
    class function sEqCmp(pA, pB: PByte; aAStep, aBStep, aCount: NativeInt; aTol: Single): Boolean; static;
    class function dEqCmp(pA, pB: PByte; aAStep, aBStep, aCount: NativeInt; aTol: Double): Boolean; static;
  public
    class function AllClose<T>(const aA: INDArray<T>; const aB: T; aCmp: TNDAEqComparer<T>; const aTol: T): Boolean; overload; static;
    class function AllClose<T>(const aA, aB: INDArray<T>; aCmp: TNDAEqComparer<T>; const aTol: T): Boolean; overload; static;
  end;

  TTensorBool = record
  private
    fArr: INDArray<Boolean>;
    function GetPart(const aIdx: INDIndexSeq): TTensorBool; inline;
    procedure SetPart(const aIdx: INDIndexSeq; const aValue: TTensorBool); inline;
    function GetShape: TNDAShape; inline;
  public
    class operator Implicit(const aArr: INDArray<Boolean>): TTensorBool;
    class operator Implicit(const aArr: TTensorBool): INDArray<Boolean>;
{$ifdef FPC}
    /// <summary>Returns the same backing array as an untyped interface.</summary>
    class operator Implicit(const aArr: TTensorBool): INDArray;
{$endif}
//    class operator Implicit(const aArr: TTensorBool): INDMaskIndex;
    class operator LogicalAnd(const A, B: TTensorBool): TTensorBool;
    class operator LogicalOr(const A, B: TTensorBool): TTensorBool;
    class operator LogicalXor(const A, B: TTensorBool): TTensorBool;
    class operator LogicalNot(const A: TTensorBool): TTensorBool;

    property NDA: INDArray<Boolean> read fArr;
    property Shape: TNDAShape read GetShape;
    property Part[const aIdx: INDIndexSeq]: TTensorBool read GetPart write SetPart; default;
  end;

  TTensorI32 = record
  private
    fArr: INDArray<Integer>;
    function GetPart(const aIdx: INDIndexSeq): TTensorI32; inline;
    procedure SetPart(const aIdx: INDIndexSeq; const aValue: TTensorI32); inline;
    function GetShape: TNDAShape; inline;
  public
    class operator Implicit(const aArr: INDArray<Integer>): TTensorI32; inline;
    class operator Implicit(const aArr: TTensorI32): INDArray<Integer>; inline;
{$ifdef FPC}
    /// <summary>Returns the same backing array as an untyped interface.</summary>
    class operator Implicit(const aArr: TTensorI32): INDArray;
{$endif}
    class operator Add(const A, B: TTensorI32): TTensorI32;
    class operator Add(const A: TTensorI32; B: Integer): TTensorI32;
    class operator Add(A: Integer; const B: TTensorI32): TTensorI32;
    class operator Subtract(const A, B: TTensorI32): TTensorI32;
    class operator Subtract(const A: TTensorI32; B: Integer): TTensorI32;
    class operator Subtract(A: Integer; const B: TTensorI32): TTensorI32;
    class operator Multiply(const A, B: TTensorI32): TTensorI32;
    class operator Multiply(const A: TTensorI32; B: Integer): TTensorI32;
    class operator Multiply(A: Integer; const B: TTensorI32): TTensorI32;
    class operator Equal(const A, B: TTensorI32): TTensorBool;
    class operator NotEqual(const A, B: TTensorI32): TTensorBool;
    class operator GreaterThan(const A, B: TTensorI32): TTensorBool;
    class operator GreaterThan(const A: TTensorI32; B: Integer): TTensorBool;
    class operator GreaterThanOrEqual(const A, B: TTensorI32): TTensorBool;
    class operator LessThan(const A, B: TTensorI32): TTensorBool;
    class operator LessThan(const A: TTensorI32; B: Integer): TTensorBool;
    class operator LessThanOrEqual(const A, B: TTensorI32): TTensorBool;
    procedure MaskBy(const aMask: TTensorBool);

    property NDA: INDArray<Integer> read fArr;
    property Shape: TNDAShape read GetShape;
    property Part[const aIdx: INDIndexSeq]: TTensorI32 read GetPart write SetPart; default;
  end;

  TTensorI64 = record
  private
    fArr: INDArray<Int64>;
    function GetPart(const aIdx: INDIndexSeq): TTensorI64; inline;
    procedure SetPart(const aIdx: INDIndexSeq; const aValue: TTensorI64); inline;
    function GetShape: TNDAShape; inline;
  public
    class operator Implicit(const aArr: INDArray<Int64>): TTensorI64;
    class operator Implicit(const aArr: TTensorI64): INDArray<Int64>;
{$ifdef FPC}
    /// <summary>Returns the same backing array as an untyped interface.</summary>
    class operator Implicit(const aArr: TTensorI64): INDArray;
{$endif}
    class operator Add(const A, B: TTensorI64): TTensorI64;
    class operator Add(const A: TTensorI64; const B: Int64): TTensorI64;
    class operator Add(const A: Int64; const B: TTensorI64): TTensorI64;
    class operator Subtract(const A, B: TTensorI64): TTensorI64;
    class operator Subtract(const A: TTensorI64; const B: Int64): TTensorI64;
    class operator Subtract(const A: Int64; const B: TTensorI64): TTensorI64;
    class operator Multiply(const A, B: TTensorI64): TTensorI64;
    class operator Multiply(const A: TTensorI64; const B: Int64): TTensorI64;
    class operator Multiply(const A: Int64; const B: TTensorI64): TTensorI64;
    procedure AddTo(const aArr: TTensorI64); overload;
    procedure AddTo(const aValue: Int64); overload;
    procedure MultiplyBy(const aArr: TTensorI64); overload;
    procedure MultiplyBy(const aValue: Int64); overload;

    property NDA: INDArray<Int64> read fArr;
    property Shape: TNDAShape read GetShape;
    property Part[const aIdx: INDIndexSeq]: TTensorI64 read GetPart write SetPart; default;
  end;

  TTensorF32 = record
  private
    fArr: INDArray<Single>;
    function GetPart(const aIdx: INDIndexSeq): TTensorF32; inline;
    procedure SetPart(const aIdx: INDIndexSeq; const aValue: TTensorF32); inline;
    function GetShape: TNDAShape; inline;
  public
    class operator Implicit(const aArr: INDArray<Single>): TTensorF32;
    class operator Implicit(const aArr: TTensorF32): INDArray<Single>;
{$ifdef FPC}
    /// <summary>Returns the same backing array as an untyped interface.</summary>
    class operator Implicit(const aArr: TTensorF32): INDArray;
{$endif}
    class operator Implicit(const aArr: TTensorI32): TTensorF32;
    class operator Add(const A, B: TTensorF32): TTensorF32;
    class operator Add(const A: TTensorF32; B: Single): TTensorF32;
    class operator Add(A: Single; const B: TTensorF32): TTensorF32;
    class operator Subtract(const A, B: TTensorF32): TTensorF32;
    class operator Subtract(const A: TTensorF32; B: Single): TTensorF32;
    class operator Subtract(A: Single; const B: TTensorF32): TTensorF32;
    class operator Multiply(const A, B: TTensorF32): TTensorF32;
    class operator Multiply(const A: TTensorF32; B: Single): TTensorF32;
    class operator Multiply(A: Single; const B: TTensorF32): TTensorF32;
    class operator Divide(const A, B: TTensorF32): TTensorF32;
    class operator Divide(const A: TTensorF32; B: Single): TTensorF32;
    class operator Divide(A: Single; const B: TTensorF32): TTensorF32;
    procedure AddTo(const aArr: TTensorF32); overload;
    procedure AddTo(const aValue: Single); overload;
    procedure SubtractFrom(const aArr: TTensorF32); overload;
    procedure SubtractFrom(const aValue: Single); overload;
    procedure MultiplyBy(const aArr: TTensorF32); overload;
    procedure MultiplyBy(const aValue: Single); overload;
    procedure DivideBy(const aArr: TTensorF32); overload;
    procedure DivideBy(const aValue: Single); overload;

    property NDA: INDArray<Single> read fArr;
    property Shape: TNDAShape read GetShape;
    property Part[const aIdx: INDIndexSeq]: TTensorF32 read GetPart write SetPart; default;
  end;

  TTensorF64 = record
  private
    fArr: INDArray<Double>;
    function GetPart(const aIdx: INDIndexSeq): TTensorF64; inline;
    procedure SetPart(const aIdx: INDIndexSeq; const aValue: TTensorF64); inline;
    function GetShape: TNDAShape; inline;
  public
    class operator Implicit(const aArr: INDArray<Double>): TTensorF64;
    class operator Implicit(const aArr: TTensorF64): INDArray<Double>;
{$ifdef FPC}
    /// <summary>Returns the same backing array as an untyped interface.</summary>
    class operator Implicit(const aArr: TTensorF64): INDArray;
{$endif}
    class operator Implicit(const aArr: INDArray<Single>): TTensorF64;
    class operator Add(const A, B: TTensorF64): TTensorF64;
    class operator Add(const A: TTensorF64; const B: Double): TTensorF64;
    class operator Add(const A: Double; const B: TTensorF64): TTensorF64;
    class operator Subtract(const A, B: TTensorF64): TTensorF64;
    class operator Subtract(const A: TTensorF64; const B: Double): TTensorF64;
    class operator Subtract(const A: Double; const B: TTensorF64): TTensorF64;
    class operator Multiply(const A, B: TTensorF64): TTensorF64;
    class operator Multiply(const A: TTensorF64; const B: Double): TTensorF64;
    class operator Multiply(const A: Double; const B: TTensorF64): TTensorF64;
    class operator Divide(const A, B: TTensorF64): TTensorF64;
    class operator Divide(const A: TTensorF64; B: Double): TTensorF64;
    class operator Divide(A: Double; const B: TTensorF64): TTensorF64;
    procedure AddTo(const aArr: TTensorF64); overload;
    procedure AddTo(const aValue: Double); overload;
    procedure SubtractFrom(const aArr: TTensorF64); overload;
    procedure SubtractFrom(const aValue: Double); overload;
    procedure MultiplyBy(const aArr: TTensorF64); overload;
    procedure MultiplyBy(const aValue: Double); overload;
    procedure DivideBy(const aArr: TTensorF64); overload;
    procedure DivideBy(const aValue: Double); overload;

    property NDA: INDArray<Double> read fArr;
    property Shape: TNDAShape read GetShape;
    property Part[const aIdx: INDIndexSeq]: TTensorF64 read GetPart write SetPart; default;
  end;

  TTensorC64 = record
  private
    fArr: INDArray<TCmplx64>;
    function GetPart(const aIdx: INDIndexSeq): TTensorC64; inline;
    procedure SetPart(const aIdx: INDIndexSeq; const aValue: TTensorC64); inline;
    function GetShape: TNDAShape; inline;
  public
    class operator Implicit(const aArr: INDArray<TCmplx64>): TTensorC64;
    class operator Implicit(const aArr: TTensorC64): INDArray<TCmplx64>;
{$ifdef FPC}
    /// <summary>Returns the same backing array as an untyped interface.</summary>
    class operator Implicit(const aArr: TTensorC64): INDArray;
{$endif}
    class operator Multiply(const A, B: TTensorC64): TTensorC64;

    property NDA: INDArray<TCmplx64> read fArr;
    property Shape: TNDAShape read GetShape;
    property Part[const aIdx: INDIndexSeq]: TTensorC64 read GetPart write SetPart; default;
  end;

  TTensorC128 = record
  private
    fArr: INDArray<TCmplx128>;
    function GetPart(const aIdx: INDIndexSeq): TTensorC128; inline;
    procedure SetPart(const aIdx: INDIndexSeq; const aValue: TTensorC128); inline;
    function GetShape: TNDAShape; inline;
  public
    class operator Implicit(const aArr: INDArray<TCmplx128>): TTensorC128;
    class operator Implicit(const aArr: TTensorC128): INDArray<TCmplx128>;
{$ifdef FPC}
    /// <summary>Returns the same backing array as an untyped interface.</summary>
    class operator Implicit(const aArr: TTensorC128): INDArray;
{$endif}
    class operator Add(const A, B: TTensorC128): TTensorC128;
    class operator Add(const A: TTensorC128; const B: TCmplx128): TTensorC128;
    class operator Add(const A: TCmplx128; const B: TTensorC128): TTensorC128;
    class operator Add(const A: TTensorC128; const B: Double): TTensorC128;
    class operator Add(const A: Double; const B: TTensorC128): TTensorC128;
    class operator Subtract(const A, B: TTensorC128): TTensorC128;
    class operator Subtract(const A: TTensorC128; const B: TCmplx128): TTensorC128;
    class operator Subtract(const A: TCmplx128; const B: TTensorC128): TTensorC128;
    class operator Multiply(const A, B: TTensorC128): TTensorC128;
    class operator Multiply(const A: TTensorC128; const B: TCmplx128): TTensorC128;
    class operator Multiply(const A: TCmplx128; const B: TTensorC128): TTensorC128;
    class operator Divide(const A, B: TTensorC128): TTensorC128;
    class operator Divide(const A: TTensorC128; const B: TCmplx128): TTensorC128;
    class operator Divide(const A: TCmplx128; const B: TTensorC128): TTensorC128;
    class operator Divide(const A: TTensorC128; const B: Double): TTensorC128;
    class operator Subtract(const A: TTensorC128; const B: Double): TTensorC128;
    class operator Subtract(const A: Double; const B: TTensorC128): TTensorC128;
    class operator Multiply(const A: TTensorC128; const B: Double): TTensorC128;
    class operator Multiply(const A: Double; const B: TTensorC128): TTensorC128;
    class operator Divide(const A: Double; const B: TTensorC128): TTensorC128;
    procedure Assign(const A: TTensorC128); inline;
    procedure AddTo(const aArr: TTensorC128); overload;
    procedure AddTo(const aValue: TCmplx128); overload;
    procedure SubtractFrom(const aArr: TTensorC128); overload;
    procedure SubtractFrom(const aValue: TCmplx128); overload;
    procedure MultiplyBy(const aArr: TTensorC128); overload;
    procedure MultiplyBy(const aValue: TCmplx128); overload;
    procedure DivideBy(const aArr: TTensorC128); overload;
    procedure DivideBy(const aValue: TCmplx128); overload;

    property NDA: INDArray<TCmplx128> read fArr;
    property Shape: TNDAShape read GetShape;
    property Part[const aIdx: INDIndexSeq]: TTensorC128 read GetPart write SetPart; default;
  end;

  function ndaAllClose(const aA, aB: INDArray<Integer>; aTol: Integer = 0): Boolean;  overload;
  function ndaAllClose(const aA, aB: INDArray<Single>; aTol: Single = 1e-5): Boolean; overload;
  function ndaAllClose(const aA: INDArray<Single>; aB: Single; aTol: Single = 1e-5): Boolean; overload;
  function ndaAllClose(const aA, aB: INDArray<Double>; aTol: Double = cEpsF64): Boolean; overload;
  function ndaAllClose(const aA: INDArray<Double>; aB: Double; aTol: Double = cEpsF64): Boolean; overload;

  function ndaAdd(const aArrays: array of INDArray; var aRes: INDArray): Boolean; overload;
  function ndaAdd(const aArrays: array of INDArray<Integer>): INDArray<Integer>; overload;
  function ndaAdd(const aArrays: array of INDArray<Int64>): INDArray<Int64>; overload;
  function ndaAdd(const aArrays: array of INDArray<Single>): INDArray<Single>; overload;
  function ndaAdd(const aArrays: array of INDArray<Double>): INDArray<Double>; overload;

  function ndaMultiply(const aArrays: array of INDArray; var aRes: INDArray): Boolean; overload;
  function ndaMultiply(const aArrays: array of INDArray<Integer>): INDArray<Integer>; overload;
  function ndaMultiply(const aArrays: array of INDArray<Int64>): INDArray<Int64>; overload;
  function ndaMultiply(const aArrays: array of INDArray<Single>): INDArray<Single>; overload;
  function ndaMultiply(const aArrays: array of INDArray<Double>): INDArray<Double>; overload;

implementation

uses
    panda.cvArithmetic
  , panda.cvCmp
  , Math
  ;

{$region 'Common masking functions'}

// L <- L and R
procedure MaskR_4B(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
begin
  if IncR = 0 then begin
    if not PBoolean(R)^ then begin
      if IncL = cI32Sz then begin
        FillChar(L^, N * cI32Sz, 0);
        exit;
      end;

      pEnd := L + N * IncL;
      while L <> pEnd do begin
        PInteger(L)^ := 0;
        Inc(L, IncL);
      end;
    end;
    exit;
  end;

  pEnd := L + N * IncL;
  while L <> pEnd do begin
    if not PBoolean(R)^ then
      PInteger(L)^ := 0;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

{$endregion}

{$region 'TNDAArith'}

class function TNDAArith.iEqCmp(pA, pB: PByte; aAStep, aBStep, aCount: NativeInt; aTol: Integer): Boolean;
var pEnd: PByte;
    i: Integer;
begin
  if aAStep = 0 then begin
    i := PInteger(pA)^;
    pEnd := pB + aBStep * aCount;
    while pB <> pEnd do begin
      if Abs(PInteger(pB)^ - i) > aTol then exit(False);
      Inc(pB, aBStep);
    end;
    exit(True);
  end;

  if aBStep = 0 then begin
    i := PInteger(pB)^;
    pEnd := pA + aAStep * aCount;
    while pA <> pEnd do begin
      if Abs(PInteger(pA)^ - i) > aTol then exit(False);
      Inc(pA, aAStep);
    end;
    exit(True);
  end;

  pEnd := pA + aAStep * aCount;
  while pA <> pEnd do begin
    if Abs(PInteger(pA)^ - PInteger(pB)^) > aTol then exit(False);
    Inc(pA, aAStep);
    Inc(pB, aBStep);
  end;
  Result := True;
end;

class function TNDAArith.sEqCmp(pA, pB: PByte; aAStep, aBStep, aCount: NativeInt; aTol: Single): Boolean;
var pEnd: PByte;
    s: Single;
begin
  if aAStep = 0 then begin
    s := PSingle(pA)^;
    pEnd := pB + aBStep * aCount;
    while pB <> pEnd do begin
      if Abs(PSingle(pB)^ - s) > aTol then exit(False);
      Inc(pB, aBStep);
    end;
    exit(True);
  end;

  if aBStep = 0 then begin
    s := PSingle(pB)^;
    pEnd := pA + aAStep * aCount;
    while pA <> pEnd do begin
      if Abs(PSingle(pA)^ - s) > aTol then exit(False);
      Inc(pA, aAStep);
    end;
    exit(True);
  end;

  pEnd := pA + aAStep * aCount;
  while pA <> pEnd do begin
    if Abs(PSingle(pA)^ - PSingle(pB)^) > aTol then exit(False);
    Inc(pA, aAStep);
    Inc(pB, aBStep);
  end;
  Result := True;
end;

class function TNDAArith.dEqCmp(pA, pB: PByte; aAStep, aBStep, aCount: NativeInt; aTol: Double): Boolean;
var pEnd: PByte;
    s: Double;
begin
  if aAStep = 0 then begin
    s := PDouble(pA)^;
    pEnd := pB + aBStep * aCount;
    while pB <> pEnd do begin
      if Abs(PDouble(pB)^ - s) > aTol then exit(False);
      Inc(pB, aBStep);
    end;
    exit(True);
  end;

  if aBStep = 0 then begin
    s := PDouble(pB)^;
    pEnd := pA + aAStep * aCount;
    while pA <> pEnd do begin
      if Abs(PDouble(pA)^ - s) > aTol then exit(False);
      Inc(pA, aAStep);
    end;
    exit(True);
  end;

  pEnd := pA + aAStep * aCount;
  while pA <> pEnd do begin
    if Abs(PDouble(pA)^ - PDouble(pB)^) > aTol then exit(False);
    Inc(pA, aAStep);
    Inc(pB, aBStep);
  end;
  Result := True;
end;

class function TNDAArith.AllClose<T>(const aA: INDArray<T>; const aB: T; aCmp: TNDAEqComparer<T>; const aTol: T): Boolean;
var itA: TNDAIt;
    count, sA: NativeInt;
    hiDim: Integer;
begin
  hiDim := aA.NDim - 1;
  count := aA.Shape[hiDim];
  sA := aA.Strides[hiDim];
  if hiDim = 0 then begin
    Result := aCmp(aA.Data, @aB, sA, 0, count, aTol);
    exit;
  end;

  itA := TNDAIt.Create(aA, hiDim - 1);
  try
    while itA.MoveNext do
      if not aCmp(itA.Current, @aB, sA, 0, count, aTol) then exit(False);
    Result := True;
  finally
    itA.Free;
  end;
end;

class function TNDAArith.AllClose<T>(const aA, aB: INDArray<T>; aCmp: TNDAEqComparer<T>; const aTol: T): Boolean;
var itA, itB: TNDAIt;
    count, sA, sB: NativeInt;
    hiDim: Integer;
begin
  if not SameShapeQ(aA, aB) then
    raise ENDAIndexError.Create('Error Message');

  hiDim := aA.NDim - 1;
  count := aA.Shape[hiDim];
  sA := aA.Strides[hiDim];
  sB := aB.Strides[hiDim];
  if hiDim = 0 then begin
    Result := aCmp(aA.Data, aB.Data, sA, sB, count, aTol);
    exit;
  end;

  itA := TNDAIt.Create(aA, hiDim - 1);
  itB := TNDAIt.Create(aB, hiDim - 1);
  try
    while itA.MoveNext and itB.MoveNext do
      if not aCmp(itA.Current, itB.Current, sA, sB, count, aTol) then exit(False);
    Result := True;
  finally
    itA.Free;
    itB.Free;
  end;
end;

{$endregion}

{$region 'TTensorBool'}

{$region 'LR functions'}

procedure AndL_Bool(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
begin
  if IncL = 0 then begin
    // R <- l and R
    if not PBoolean(L)^ then begin
      pEnd := R + N * IncR;
      while R <> pEnd do begin
        PBoolean(R)^ := False;
        Inc(R, IncR);
      end;
    end;
    exit;
  end;

  // R <- L and R
  if (IncR = 1) and (IncL = 1) then begin
    VecAnd(R, L, R, N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PBoolean(R)^ := PBoolean(L)^ and PBoolean(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure AndR_Bool(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  AndL_Bool(N, R, IncR, L, IncL);
end;

procedure OrL_Bool(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
begin
  if IncL = 0 then begin
    // R <- l or R
    if PBoolean(L)^ then begin
      pEnd := R + N * IncR;
      while R <> pEnd do begin
        PBoolean(R)^ := True;
        Inc(R, IncR);
      end;
    end;
    exit;
  end;

  // R <- L or R
  if (IncR = 1) and (IncL = 1) then begin
    VecOr(R, L, R, N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PBoolean(R)^ := PBoolean(L)^ or PBoolean(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure OrR_Bool(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  OrL_Bool(N, R, IncR, L, IncL);
end;

procedure XorL_Bool(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
begin
  if IncL = 0 then begin
    // R <- l xor R
    if PBoolean(L)^ then begin
      pEnd := R + N * IncR;
      while R <> pEnd do begin
        PBoolean(R)^ := not PBoolean(R)^;
        Inc(R, IncR);
      end;
    end;
    exit;
  end;

  // R <- L xor R
  if (IncR = 1) and (IncL = 1) then begin
    VecXor(R, L, R, N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PBoolean(R)^ := PBoolean(L)^ xor PBoolean(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure XorR_Bool(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  XorL_Bool(N, R, IncR, L, IncL);
end;

procedure NotR_Bool(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
begin
  if IncL = 1 then begin
    VecBoolNot(L, L, N);
    exit;
  end;

  pEnd := L + N * IncL;
  while L <> pEnd do begin
    PBoolean(L)^ := not PBoolean(L)^;
    Inc(L, IncL);
  end;
end;

{$endregion}

class operator TTensorBool.Implicit(const aArr: INDArray<Boolean>): TTensorBool;
begin
  Result.fArr := aArr;
end;

{$ifdef FPC}
class operator TTensorBool.Implicit(const aArr: TTensorBool): INDArray;
begin
  Result := aArr.fArr;
end;
{$endif}

class operator TTensorBool.Implicit(const aArr: TTensorBool): INDArray<Boolean>;
begin
  Result := aArr.fArr;
end;

class operator TTensorBool.LogicalAnd(const A, B: TTensorBool): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Boolean>(A, B, Result.fArr, AndL_Bool, AndR_Bool);
end;

class operator TTensorBool.LogicalOr(const A, B: TTensorBool): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Boolean>(A, B, Result.fArr, OrL_Bool, OrR_Bool);
end;

class operator TTensorBool.LogicalXor(const A, B: TTensorBool): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Boolean>(A, B, Result.fArr, XorL_Bool, XorR_Bool);
end;

class operator TTensorBool.LogicalNot(const A: TTensorBool): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Boolean>(A, A, Result.fArr, nil, NotR_Bool);
end;

function TTensorBool.GetPart(const aIdx: INDIndexSeq): TTensorBool;
begin
  Result := fArr[aIdx];
end;

procedure TTensorBool.SetPart(const aIdx: INDIndexSeq; const aValue: TTensorBool);
begin
  fArr[aIdx] := aValue;
end;

function TTensorBool.GetShape: TNDAShape;
begin
  Result := fArr.Shape;
end;

{$endregion}

{$region 'TTensorI32'}

{$region 'LR functions'}

procedure AddL_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  if IncL = 0 then begin
    // R <- L + R
    s := PInteger(L)^;
    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PInteger(R)^ := s + PInteger(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L + R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PInteger(R)^ := PInteger(L)^ + PInteger(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure AddR_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  AddL_I32(N, R, IncR, L, IncL);
end;

procedure SubL_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  if IncL = 0 then begin
    // R <- L - R
    s := PInteger(L)^;
    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PInteger(R)^ := s - PInteger(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L - R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PInteger(R)^ := PInteger(L)^ - PInteger(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure SubR_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  if IncR = 0 then begin
    // L <- L - R
    s := PInteger(R)^;
    pEnd := L + N * IncL;
    while L <> pEnd do begin
      PInteger(L)^ := PInteger(L)^ - s;
      Inc(L, IncL);
    end;

    exit;
  end;

  // L <- L - R
  pEnd := L + N * IncL;
  while L <> pEnd do begin
    PInteger(L)^ := PInteger(L)^ - PInteger(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulL_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  if IncL = 0 then begin
    // R <- L * R
    s := PInteger(L)^;
    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PInteger(R)^ := s * PInteger(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L * R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PInteger(R)^ := PInteger(L)^ * PInteger(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulR_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  MulL_I32(N, R, IncR, L, IncL);
end;

procedure Equal_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt;
  Y: PByte; IncY: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  pEnd := Y + N * IncY;
  if IncL = 0 then begin
    // Y <- l = R
    s := PInteger(L)^;
    while Y <> pEnd do begin
      PBoolean(Y)^ := (s = PInteger(R)^);
      Inc(R, IncR);
      Inc(Y, IncY);
    end;

    exit;
  end;

  if IncR = 0 then begin
    // Y <- L = r
    s := PInteger(R)^;
    while Y <> pEnd do begin
      PBoolean(Y)^ := (PInteger(L)^ = s);
      Inc(L, IncL);
      Inc(Y, IncY);
    end;

    exit;
  end;

  // Y <- L = R
  while Y <> pEnd do begin
    PBoolean(Y)^ := (PInteger(L)^ = PInteger(R)^);
    Inc(L, IncL);
    Inc(R, IncR);
    Inc(Y, IncY);
  end;
end;

procedure NotEqual_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt;
  Y: PByte; IncY: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  pEnd := Y + N * IncY;
  if IncL = 0 then begin
    // Y <- l <> R
    s := PInteger(L)^;
    while Y <> pEnd do begin
      PBoolean(Y)^ := (s <> PInteger(R)^);
      Inc(R, IncR);
      Inc(Y, IncY);
    end;

    exit;
  end;

  if IncR = 0 then begin
    // Y <- L <> r
    s := PInteger(R)^;
    while Y <> pEnd do begin
      PBoolean(Y)^ := (PInteger(L)^ <> s);
      Inc(L, IncL);
      Inc(Y, IncY);
    end;

    exit;
  end;

  // Y <- L <> R
  while Y <> pEnd do begin
    PBoolean(Y)^ := (PInteger(L)^ <> PInteger(R)^);
    Inc(L, IncL);
    Inc(R, IncR);
    Inc(Y, IncY);
  end;
end;

procedure GT_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt;
  Y: PByte; IncY: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  pEnd := Y + N * IncY;
  if IncL = 0 then begin
    // Y <- l > R
    s := PInteger(L)^;
    if (IncR = cI32Sz) and (IncY = cBoolSz) then begin
      CmpLT(PInteger(R), s, PBoolean(Y), N);
      exit;
    end;

    while Y <> pEnd do begin
      PBoolean(Y)^ := (s > PInteger(R)^);
      Inc(R, IncR);
      Inc(Y, IncY);
    end;

    exit;
  end;

  if IncR = 0 then begin
    // Y <- L > r
    s := PInteger(R)^;
    if (IncL = cI32Sz) and (IncY = cBoolSz) then begin
      CmpGT(PInteger(L), s, PBoolean(Y), N);
      exit;
    end;

    while Y <> pEnd do begin
      PBoolean(Y)^ := (PInteger(L)^ > s);
      Inc(L, IncL);
      Inc(Y, IncY);
    end;

    exit;
  end;

  // Y <- L > R
  if (IncL = cI32Sz) and (IncR = cI32Sz) and (IncY = cBoolSz) then begin
    CmpGT(PInteger(L), PInteger(R), PBoolean(Y), N);
    exit;
  end;

  while Y <> pEnd do begin
    PBoolean(Y)^ := (PInteger(L)^ > PInteger(R)^);
    Inc(L, IncL);
    Inc(R, IncR);
    Inc(Y, IncY);
  end;
end;

procedure GTE_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt;
  Y: PByte; IncY: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  pEnd := Y + N * IncY;
  if IncL = 0 then begin
    // Y <- l >= R
    s := PInteger(L)^;
    if (IncR = cI32Sz) and (IncY = cBoolSz) then begin
      CmpLTE(PInteger(R), s, PBoolean(Y), N);
      exit;
    end;

    while Y <> pEnd do begin
      PBoolean(Y)^ := (s >= PInteger(R)^);
      Inc(R, IncR);
      Inc(Y, IncY);
    end;

    exit;
  end;

  if IncR = 0 then begin
    // Y <- L >= r
    s := PInteger(R)^;
    if (IncL = cI32Sz) and (IncY = cBoolSz) then begin
      CmpGTE(PInteger(L), s, PBoolean(Y), N);
      exit;
    end;

    while Y <> pEnd do begin
      PBoolean(Y)^ := (PInteger(L)^ >= s);
      Inc(L, IncL);
      Inc(Y, IncY);
    end;

    exit;
  end;

  // Y <- L >= R
  if (IncL = cI32Sz) and (IncR = cI32Sz) and (IncY = cBoolSz) then begin
    CmpGTE(PInteger(L), PInteger(R), PBoolean(Y), N);
    exit;
  end;

  while Y <> pEnd do begin
    PBoolean(Y)^ := (PInteger(L)^ >= PInteger(R)^);
    Inc(L, IncL);
    Inc(R, IncR);
    Inc(Y, IncY);
  end;
end;

procedure LT_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt;
  Y: PByte; IncY: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  pEnd := Y + N * IncY;
  if IncL = 0 then begin
    // Y <- l < R
    s := PInteger(L)^;
    if (IncR = cI32Sz) and (IncY = cBoolSz) then begin
      CmpGT(PInteger(R), s, PBoolean(Y), N); // R > l
      exit;
    end;

    while Y <> pEnd do begin
      PBoolean(Y)^ := (s < PInteger(R)^);
      Inc(R, IncR);
      Inc(Y, IncY);
    end;

    exit;
  end;

  if IncR = 0 then begin
    // Y <- L < r
    s := PInteger(R)^;
    if (IncL = cI32Sz) and (IncY = cBoolSz) then begin
      CmpLT(PInteger(L), s, PBoolean(Y), N);
      exit;
    end;

    while Y <> pEnd do begin
      PBoolean(Y)^ := (PInteger(L)^ < s);
      Inc(L, IncL);
      Inc(Y, IncY);
    end;

    exit;
  end;

  // Y <- L < R
  if (IncL = cI32Sz) and (IncR = cI32Sz) and (IncY = cBoolSz) then begin
    CmpLT(PInteger(L), PInteger(R), PBoolean(Y), N);
    exit;
  end;

  while Y <> pEnd do begin
    PBoolean(Y)^ := (PInteger(L)^ < PInteger(R)^);
    Inc(L, IncL);
    Inc(R, IncR);
    Inc(Y, IncY);
  end;
end;

procedure LTE_I32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt;
  Y: PByte; IncY: NativeInt);
var pEnd: PByte;
    s: Integer;
begin
  pEnd := Y + N * IncY;
  if IncL = 0 then begin
    // Y <- l <= R
    s := PInteger(L)^;
    if (IncR = cI32Sz) and (IncY = cBoolSz) then begin
      CmpGTE(PInteger(R), s, PBoolean(Y), N);
      exit;
    end;

    while Y <> pEnd do begin
      PBoolean(Y)^ := (s <= PInteger(R)^);
      Inc(R, IncR);
      Inc(Y, IncY);
    end;

    exit;
  end;

  if IncR = 0 then begin
    // Y <- L <= r
    s := PInteger(R)^;
    if (IncL = cI32Sz) and (IncY = cBoolSz) then begin
      CmpLTE(PInteger(L), s, PBoolean(Y), N);
      exit;
    end;

    while Y <> pEnd do begin
      PBoolean(Y)^ := (PInteger(L)^ <= s);
      Inc(L, IncL);
      Inc(Y, IncY);
    end;

    exit;
  end;

  // Y <- L <= R
  if (IncL = cI32Sz) and (IncR = cI32Sz) and (IncY = cBoolSz) then begin
    CmpLTE(PInteger(L), PInteger(R), PBoolean(Y), N);
    exit;
  end;

  while Y <> pEnd do begin
    PBoolean(Y)^ := (PInteger(L)^ <= PInteger(R)^);
    Inc(L, IncL);
    Inc(R, IncR);
    Inc(Y, IncY);
  end;
end;

{$endregion}

class operator TTensorI32.Implicit(const aArr: INDArray<Integer>): TTensorI32;
begin
  Result.fArr := aArr;
end;

{$ifdef FPC}
class operator TTensorI32.Implicit(const aArr: TTensorI32): INDArray;
begin
  Result := aArr.fArr;
end;
{$endif}

class operator TTensorI32.Implicit(const aArr: TTensorI32): INDArray<Integer>;
begin
  Result := aArr.fArr;
end;

class operator TTensorI32.Add(const A, B: TTensorI32): TTensorI32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer>(A, B, Result.fArr, AddL_I32, AddR_I32);
end;

class operator TTensorI32.Add(const A: TTensorI32; B: Integer): TTensorI32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer>(A, B, Result.fArr, AddR_I32);
end;

class operator TTensorI32.Add(A: Integer; const B: TTensorI32): TTensorI32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer>(A, B, Result.fArr, AddL_I32);
end;

class operator TTensorI32.Subtract(const A, B: TTensorI32): TTensorI32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer>(A, B, Result.fArr, SubL_I32, SubR_I32);
end;

class operator TTensorI32.Subtract(const A: TTensorI32; B: Integer): TTensorI32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer>(A, B, Result.fArr, SubR_I32);
end;

class operator TTensorI32.Subtract(A: Integer; const B: TTensorI32): TTensorI32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer>(A, B, Result.fArr, SubL_I32);
end;

class operator TTensorI32.Multiply(const A, B: TTensorI32): TTensorI32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer>(A, B, Result.fArr, MulL_I32, MulR_I32);
end;

class operator TTensorI32.Multiply(const A: TTensorI32; B: Integer): TTensorI32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer>(A, B, Result.fArr, MulR_I32);
end;

class operator TTensorI32.Multiply(A: Integer; const B: TTensorI32): TTensorI32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer>(A, B, Result.fArr, MulL_I32);
end;

class operator TTensorI32.Equal(const A, B: TTensorI32): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer, Integer, Boolean>(A, B, Result.fArr, Equal_I32);
end;

class operator TTensorI32.NotEqual(const A, B: TTensorI32): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer, Integer, Boolean>(A, B, Result.fArr, NotEqual_I32);
end;

class operator TTensorI32.GreaterThan(const A, B: TTensorI32): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer, Integer, Boolean>(A, B, Result.fArr, GT_I32);
end;

class operator TTensorI32.GreaterThan(const A: TTensorI32; B: Integer): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer, Integer, Boolean>(A, B, Result.fArr, GT_I32);
end;

class operator TTensorI32.GreaterThanOrEqual(const A, B: TTensorI32): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer, Integer, Boolean>(A, B, Result.fArr, GTE_I32);
end;

class operator TTensorI32.LessThan(const A, B: TTensorI32): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer, Integer, Boolean>(A, B, Result.fArr, LT_I32);
end;

class operator TTensorI32.LessThan(const A: TTensorI32; B: Integer): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer, Integer, Boolean>(A, B, Result.fArr, LT_I32);
end;

class operator TTensorI32.LessThanOrEqual(const A, B: TTensorI32): TTensorBool;
begin
  Result.fArr := nil;
  TNDAUt.Map<Integer, Integer, Boolean>(A, B, Result.fArr, LTE_I32);
end;

procedure TTensorI32.MaskBy(const aMask: TTensorBool);
begin
  TNDAArith.MapR(fArr, aMask.fArr, MaskR_4B);
end;

function TTensorI32.GetShape: TNDAShape;
begin
  Result := fArr.Shape;
end;

function TTensorI32.GetPart(const aIdx: INDIndexSeq): TTensorI32;
begin
  Result := fArr[aIdx];
end;

procedure TTensorI32.SetPart(const aIdx: INDIndexSeq; const aValue: TTensorI32);
begin
  fArr[aIdx] := aValue;
end;

{$endregion}

{$region 'TTensorI64'}

{$region 'LR functions'}

procedure AddL_I64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Int64;
begin
  if IncL = 0 then begin
    // R <- L + R
    s := PInt64(L)^;
    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PInt64(R)^ := s + PInt64(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L + R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PInt64(R)^ := PInt64(L)^ + PInt64(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure AddR_I64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  AddL_I64(N, R, IncR, L, IncL);
end;

procedure SubL_I64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Int64;
begin
  if IncL = 0 then begin
    // R <- L - R
    s := PInt64(L)^;
    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PInt64(R)^ := s - PInt64(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L - R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PInt64(R)^ := PInt64(L)^ - PInt64(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure SubR_I64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Int64;
begin
  if IncR = 0 then begin
    // L <- L - R
    s := PInt64(R)^;
    pEnd := L + N * IncL;
    while L <> pEnd do begin
      PInt64(L)^ := PInt64(L)^ - s;
      Inc(L, IncL);
    end;

    exit;
  end;

  // L <- L - R
  pEnd := L + N * IncL;
  while L <> pEnd do begin
    PInt64(L)^ := PInt64(L)^ - PInt64(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulL_I64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Int64;
begin
  if IncL = 0 then begin
    // R <- L * R
    s := PInt64(L)^;
    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PInt64(R)^ := s * PInt64(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L * R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PInt64(R)^ := PInt64(L)^ * PInt64(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulR_I64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  MulL_I64(N, R, IncR, L, IncL);
end;

{$endregion}

class operator TTensorI64.Implicit(const aArr: INDArray<Int64>): TTensorI64;
begin
  Result.fArr := aArr;
end;

{$ifdef FPC}
class operator TTensorI64.Implicit(const aArr: TTensorI64): INDArray;
begin
  Result := aArr.fArr;
end;
{$endif}

class operator TTensorI64.Implicit(const aArr: TTensorI64): INDArray<Int64>;
begin
  Result := aArr.fArr;
end;

class operator TTensorI64.Add(const A, B: TTensorI64): TTensorI64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Int64>(A, B, Result.fArr, AddL_I64, AddR_I64);
end;

class operator TTensorI64.Add(const A: TTensorI64; const B: Int64): TTensorI64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Int64>(A, B, Result.fArr, AddR_I64);
end;

class operator TTensorI64.Add(const A: Int64; const B: TTensorI64): TTensorI64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Int64>(A, B, Result.fArr, AddL_I64);
end;

class operator TTensorI64.Subtract(const A, B: TTensorI64): TTensorI64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Int64>(A, B, Result.fArr, SubL_I64, SubR_I64);
end;

class operator TTensorI64.Subtract(const A: TTensorI64; const B: Int64): TTensorI64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Int64>(A, B, Result.fArr, SubR_I64);
end;

class operator TTensorI64.Subtract(const A: Int64; const B: TTensorI64): TTensorI64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Int64>(A, B, Result.fArr, SubL_I64);
end;

class operator TTensorI64.Multiply(const A, B: TTensorI64): TTensorI64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Int64>(A, B, Result.fArr, MulL_I64, MulR_I64);
end;

class operator TTensorI64.Multiply(const A: Int64; const B: TTensorI64): TTensorI64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Int64>(A, B, Result.fArr, MulL_I64);
end;

class operator TTensorI64.Multiply(const A: TTensorI64; const B: Int64): TTensorI64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Int64>(A, B, Result.fArr, MulR_I64);
end;

procedure TTensorI64.AddTo(const aArr: TTensorI64);
begin
  TNDAArith.MapR(fArr, aArr.fArr, AddR_I64);
end;

procedure TTensorI64.AddTo(const aValue: Int64);
begin
  TNDAArith.MapR(fArr, @aValue, AddR_I64);
end;

procedure TTensorI64.MultiplyBy(const aArr: TTensorI64);
begin
  TNDAArith.MapR(fArr, aArr.fArr, MulR_I64);
end;

procedure TTensorI64.MultiplyBy(const aValue: Int64);
begin
  TNDAArith.MapR(fArr, @aValue, MulR_I64);
end;

function TTensorI64.GetPart(const aIdx: INDIndexSeq): TTensorI64;
begin
  Result := fArr[aIdx];
end;

procedure TTensorI64.SetPart(const aIdx: INDIndexSeq; const aValue: TTensorI64);
begin
  fArr[aIdx] := aValue;
end;

function TTensorI64.GetShape: TNDAShape;
begin
  Result := fArr.Shape;
end;

{$endregion}

{$region 'TTensorF32'}

{$region 'LR functions'}

procedure AddL_F32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Single;
begin
  if IncL = 0 then begin
    // R <- l + R
    s := PSingle(L)^;
    if IncR = cF32Sz then begin
      VecAdd(PSingle(R), s, PSingle(R), N);
      exit;
    end;

    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PSingle(R)^ := s + PSingle(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L + R
  if (IncL = cF32Sz) and (IncR = cF32Sz) then begin
    VecAdd(PSingle(L), PSingle(R), PSingle(R), N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PSingle(R)^ := PSingle(L)^ + PSingle(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure AddR_F32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  AddL_F32(N, R, IncR, L, IncL);
end;

procedure SubL_F32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Single;
begin
  if IncL = 0 then begin
    // R <- L - R
    s := PSingle(L)^;
    if IncR = cF32Sz then begin
      VecSub(s, PSingle(R), PSingle(R), N);
      exit;
    end;

    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PSingle(R)^ := s - PSingle(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L - R
  pEnd := R + N * IncR;
  if (IncL = cF32Sz) and (IncR = cF32Sz) then begin
    VecSub(PSingle(L), PSingle(R), PSingle(R), N);
    exit;
  end;

  while R <> pEnd do begin
    PSingle(R)^ := PSingle(L)^ - PSingle(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure SubR_F32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Single;
begin
  if IncR = 0 then begin
    // L <- L - R
    s := PSingle(R)^;
    if IncL = cF32Sz then begin
      VecSub(PSingle(L), s, PSingle(L), N);
      exit;
    end;

    pEnd := L + N * IncL;
    while L <> pEnd do begin
      PSingle(L)^ := PSingle(L)^ - s;
      Inc(L, IncL);
    end;

    exit;
  end;

  // L <- L - R
  if (IncL = cF32Sz) and (IncR = cF32Sz) then begin
    VecSub(PSingle(L), PSingle(R), PSingle(L), N);
    exit;
  end;

  pEnd := L + N * IncL;
  while L <> pEnd do begin
    PSingle(L)^ := PSingle(L)^ - PSingle(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulL_F32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Single;
begin
  if IncL = 0 then begin
    // R <- l * R
    s := PSingle(L)^;
    if IncR = cF32Sz then begin
      VecMul(PSingle(R), s, PSingle(R), N);
      exit;
    end;

    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PSingle(R)^ := s * PSingle(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L * R
  if (IncL = cF32Sz) and (IncR = cF32Sz) then begin
    VecMul(PSingle(L), PSingle(R), PSingle(R), N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PSingle(R)^ := PSingle(L)^ * PSingle(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulR_F32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  MulL_F32(N, R, IncR, L, IncL);
end;

procedure DivL_F32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Single;
begin
  if IncL = 0 then begin
    // R <- l / R
    s := PSingle(L)^;
    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PSingle(R)^ := s / PSingle(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L / R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PSingle(R)^ := PSingle(L)^ / PSingle(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure DivR_F32(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Single;
begin
  if IncR = 0 then begin
    // L <- L / r
    s := PSingle(R)^;
    if IncL = cF32Sz then begin
      VecMul(PSingle(L), 1/s, PSingle(L), N);
      exit;
    end;

    pEnd := L + N * IncL;
    while L <> pEnd do begin
      PSingle(L)^ := PSingle(L)^ / s;
      Inc(L, IncL);
    end;

    exit;
  end;

  // L <- L / R
  pEnd := L + N * IncL;
  while L <> pEnd do begin
    PSingle(L)^ := PSingle(L)^ / PSingle(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

{$endregion}

class operator TTensorF32.Implicit(const aArr: INDArray<Single>): TTensorF32;
begin
  Result.fArr := aArr;
end;

{$ifdef FPC}
class operator TTensorF32.Implicit(const aArr: TTensorF32): INDArray;
begin
  Result := aArr.fArr;
end;
{$endif}

class operator TTensorF32.Implicit(const aArr: TTensorF32): INDArray<Single>;
begin
  Result := aArr.fArr;
end;

class operator TTensorF32.Implicit(const aArr: TTensorI32): TTensorF32;
begin
  Result := TNDAUt.AsType<Single>(aArr.NDA);
end;

class operator TTensorF32.Add(const A, B: TTensorF32): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, AddL_F32, AddR_F32);
end;

class operator TTensorF32.Add(const A: TTensorF32; B: Single): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, AddR_F32);
end;

class operator TTensorF32.Add(A: Single; const B: TTensorF32): TTensorF32;
begin
  Result := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, AddL_F32);
end;

class operator TTensorF32.Subtract(const A, B: TTensorF32): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, SubL_F32, SubR_F32);
end;

class operator TTensorF32.Subtract(const A: TTensorF32; B: Single): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, SubR_F32);
end;

class operator TTensorF32.Subtract(A: Single; const B: TTensorF32): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, SubL_F32);
end;

class operator TTensorF32.Multiply(const A, B: TTensorF32): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, MulL_F32, MulR_F32);
end;

class operator TTensorF32.Multiply(const A: TTensorF32; B: Single): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, MulR_F32);
end;

class operator TTensorF32.Multiply(A: Single; const B: TTensorF32): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, MulL_F32);
end;

class operator TTensorF32.Divide(const A, B: TTensorF32): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, DivL_F32, DivR_F32);
end;

class operator TTensorF32.Divide(const A: TTensorF32; B: Single): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, DivR_F32);
end;

class operator TTensorF32.Divide(A: Single; const B: TTensorF32): TTensorF32;
begin
  Result.fArr := nil;
  TNDAUt.Map<Single>(A, B, Result.fArr, DivL_F32);
end;

procedure TTensorF32.AddTo(const aArr: TTensorF32);
begin
  TNDAArith.MapR(fArr, aArr.fArr, AddR_F32);
end;

procedure TTensorF32.AddTo(const aValue: Single);
begin
  TNDAArith.MapR(fArr, @aValue, AddR_F32);
end;

procedure TTensorF32.SubtractFrom(const aArr: TTensorF32);
begin
  TNDAArith.MapR(fArr, aArr.fArr, SubR_F32);
end;

procedure TTensorF32.SubtractFrom(const aValue: Single);
begin
  TNDAArith.MapR(fArr, @aValue, SubR_F32);
end;

procedure TTensorF32.MultiplyBy(const aArr: TTensorF32);
begin
  TNDAArith.MapR(fArr, aArr.fArr, MulR_F32);
end;

procedure TTensorF32.MultiplyBy(const aValue: Single);
begin
  TNDAArith.MapR(fArr, @aValue, MulR_F32);
end;

procedure TTensorF32.DivideBy(const aArr: TTensorF32);
begin
  TNDAArith.MapR(fArr, aArr.fArr, DivR_F32);
end;

procedure TTensorF32.DivideBy(const aValue: Single);
begin
  TNDAArith.MapR(fArr, @aValue, DivR_F32);
end;

function TTensorF32.GetPart(const aIdx: INDIndexSeq): TTensorF32;
begin
  Result := fArr[aIdx];
end;

procedure TTensorF32.SetPart(const aIdx: INDIndexSeq; const aValue: TTensorF32);
begin
  fArr[aIdx] := aValue;
end;

function TTensorF32.GetShape: TNDAShape;
begin
  Result := fArr.Shape;
end;

{$endregion}

{$region 'TTensorF64'}

{$region 'LR functions'}

procedure AddL_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Double;
begin
  if IncL = 0 then begin
    // R <- L + R
    s := PDouble(L)^;
    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PDouble(R)^ := s + PDouble(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L + R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PDouble(R)^ := PDouble(L)^ + PDouble(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure AddR_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  AddL_F64(N, R, IncR, L, IncL);
end;

procedure SubL_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Double;
begin
  if IncL = 0 then begin
    // R <- L - R
    s := PDouble(L)^;
    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PDouble(R)^ := s - PDouble(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L - R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PDouble(R)^ := PDouble(L)^ - PDouble(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure SubR_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Double;
begin
  if IncR = 0 then begin
    // L <- L - R
    s := PDouble(R)^;
    pEnd := L + N * IncL;
    while L <> pEnd do begin
      PDouble(L)^ := PDouble(L)^ - s;
      Inc(L, IncL);
    end;

    exit;
  end;

  // L <- L - R
  pEnd := L + N * IncL;
  while L <> pEnd do begin
    PDouble(L)^ := PDouble(L)^ - PDouble(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulL_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Double;
begin
  if IncL = 0 then begin
    // R <- L * R
    s := PDouble(L)^;
    if IncR = cF64Sz then begin
      VecMul(PDouble(R), s, PDouble(R), N);
      exit;
    end;

    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PDouble(R)^ := s * PDouble(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L * R
  if (IncR = cF64Sz) and (IncL = cF64Sz) then begin
    VecMul(PDouble(R), PDouble(L), PDouble(R), N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PDouble(R)^ := PDouble(L)^ * PDouble(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulR_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  MulL_F64(N, R, IncR, L, IncL);
end;

procedure DivL_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Double;
begin
  if IncL = 0 then begin
    // R <- L / R
    s := PDouble(L)^;
    pEnd := R + N * IncR;
    while R <> pEnd do begin
      PDouble(R)^ := s / PDouble(R)^;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L / R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    PDouble(R)^ := PDouble(L)^ / PDouble(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure DivR_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Double;
begin
  if IncR = 0 then begin
    // L <- L / R
    s := PDouble(R)^;
    pEnd := L + N * IncL;
    while L <> pEnd do begin
      PDouble(L)^ := PDouble(L)^ / s;
      Inc(L, IncL);
    end;

    exit;
  end;

  // L <- L / R
  pEnd := L + N * IncL;
  while L <> pEnd do begin
    PDouble(L)^ := PDouble(L)^ / PDouble(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

{$endregion}

class operator TTensorF64.Implicit(const aArr: INDArray<Double>): TTensorF64;
begin
  Result.fArr := aArr;
end;

{$ifdef FPC}
class operator TTensorF64.Implicit(const aArr: TTensorF64): INDArray;
begin
  Result := aArr.fArr;
end;
{$endif}

class operator TTensorF64.Implicit(const aArr: TTensorF64): INDArray<Double>;
begin
  Result := aArr.fArr;
end;

class operator TTensorF64.Implicit(const aArr: INDArray<Single>): TTensorF64;
begin
  Result := TNDAUt.AsType<Double>(aArr);
end;

class operator TTensorF64.Add(const A, B: TTensorF64): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, AddL_F64, AddR_F64);
end;

class operator TTensorF64.Add(const A: TTensorF64; const B: Double): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, AddR_F64);
end;

class operator TTensorF64.Add(const A: Double; const B: TTensorF64): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, AddL_F64);
end;

class operator TTensorF64.Subtract(const A, B: TTensorF64): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, SubL_F64, SubR_F64);
end;

class operator TTensorF64.Subtract(const A: TTensorF64; const B: Double): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, SubR_F64);
end;

class operator TTensorF64.Subtract(const A: Double; const B: TTensorF64): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, SubL_F64);
end;

class operator TTensorF64.Multiply(const A, B: TTensorF64): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, MulL_F64, MulR_F64);
end;

class operator TTensorF64.Multiply(const A: TTensorF64; const B: Double): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, MulR_F64);
end;

class operator TTensorF64.Multiply(const A: Double; const B: TTensorF64): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, MulL_F64);
end;

class operator TTensorF64.Divide(const A, B: TTensorF64): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, DivL_F64, DivR_F64);
end;

class operator TTensorF64.Divide(const A: TTensorF64; B: Double): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, DivR_F64);
end;

class operator TTensorF64.Divide(A: Double; const B: TTensorF64): TTensorF64;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double>(A, B, Result.fArr, DivL_F64);
end;

procedure TTensorF64.AddTo(const aArr: TTensorF64);
begin
  TNDAArith.MapR(fArr, aArr.fArr, AddR_F64);
end;

procedure TTensorF64.AddTo(const aValue: Double);
begin
  TNDAArith.MapR<Double>(fArr, aValue, AddR_F64);
end;

procedure TTensorF64.SubtractFrom(const aArr: TTensorF64);
begin
  TNDAArith.MapR(fArr, aArr.fArr, SubR_F64);
end;

procedure TTensorF64.SubtractFrom(const aValue: Double);
begin
  TNDAArith.MapR<Double>(fArr, aValue, SubR_F64);
end;

procedure TTensorF64.MultiplyBy(const aArr: TTensorF64);
begin
  TNDAArith.MapR(fArr, aArr.fArr, MulR_F64);
end;

procedure TTensorF64.MultiplyBy(const aValue: Double);
begin
  TNDAArith.MapR<Double>(fArr, aValue, MulR_F64);
end;

procedure TTensorF64.DivideBy(const aArr: TTensorF64);
begin
  TNDAArith.MapR(fArr, aArr.fArr, DivR_F64);
end;

procedure TTensorF64.DivideBy(const aValue: Double);
begin
  TNDAArith.MapR<Double>(fArr, aValue, DivR_F64);
end;

function TTensorF64.GetPart(const aIdx: INDIndexSeq): TTensorF64;
begin
  Result := fArr[aIdx];
end;

procedure TTensorF64.SetPart(const aIdx: INDIndexSeq; const aValue: TTensorF64);
begin
  fArr[aIdx] := aValue;
end;

function TTensorF64.GetShape: TNDAShape;
begin
  Result := fArr.Shape;
end;

{$endregion}

{$region 'TTensorC64'}

{$region 'LR functions'}

procedure MulL_C64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: TCmplx64;
    tmpRe: Single;
begin
  if IncL = 0 then begin
    // R <- l * R
    s := PCmplx64(L)^;
    if IncR = cC64Sz then begin
      VecMul(PCmplx64(R), s, PCmplx64(R), N);
      exit;
    end;

    pEnd := R + N * IncR;
    while R <> pEnd do begin
      with PCmplx64(R)^ do begin
        tmpRe := Re;
        Re := s.Re * tmpRe - s.Im * Im;
        Im := s.Re * Im + s.Im * tmpRe;
      end;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L * R
  if (IncL = cC64Sz) and (IncR = cC64Sz) then begin
    VecMul(PCmplx64(L), PCmplx64(R), PCmplx64(R), N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    s := PCmplx64(L)^;
    with PCmplx64(R)^ do begin
      tmpRe := Re;
      Re := s.Re * tmpRe - s.Im * Im;
      Im := s.Re * Im + s.Im * tmpRe;
    end;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulR_C64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  MulL_C64(N, R, IncR, L, IncL);
end;

{$endregion}

class operator TTensorC64.Implicit(const aArr: INDArray<TCmplx64>): TTensorC64;
begin
  Result.fArr := aArr;
end;

{$ifdef FPC}
class operator TTensorC64.Implicit(const aArr: TTensorC64): INDArray;
begin
  Result := aArr.fArr;
end;
{$endif}

class operator TTensorC64.Implicit(const aArr: TTensorC64): INDArray<TCmplx64>;
begin
  Result := aArr.fArr;
end;

class operator TTensorC64.Multiply(const A, B: TTensorC64): TTensorC64;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx64>(A, B, Result.fArr, MulL_C64, MulR_C64);
end;

function TTensorC64.GetPart(const aIdx: INDIndexSeq): TTensorC64;
begin
  Result := fArr[aIdx];
end;

procedure TTensorC64.SetPart(const aIdx: INDIndexSeq; const aValue: TTensorC64);
begin
  fArr[aIdx] := aValue;
end;

function TTensorC64.GetShape: TNDAShape;
begin
  Result := fArr.Shape;
end;

{$endregion}

{$region 'TTensorC128'}

{$region 'LR functions'}

procedure AddL_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: TCmplx128;
begin
  if IncL = 0 then begin
    // R <- l + R
    s := PCmplx128(L)^;
    if IncR = cC128Sz then begin
      VecAdd(PCmplx128(R), s, PCmplx128(R), N);
      exit;
    end;

    pEnd := R + N * IncR;
    while R <> pEnd do begin
      with PCmplx128(R)^ do begin
        Re := s.Re + Re;
        Im := s.Im + Im;
      end;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L + R
  if (IncL = cC128Sz) and (IncR = cC128Sz) then begin
    VecAdd(PCmplx128(L), PCmplx128(R), PCmplx128(R), N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    with PCmplx128(R)^ do begin
      Re := PCmplx128(L)^.Re + Re;
      Im := PCmplx128(L)^.Im + Im;
    end;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure AddR_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  AddL_C128(N, R, IncR, L, IncL);
end;

procedure SubL_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: TCmplx128;
begin
  if IncL = 0 then begin
    // R <- L - R
    s := PCmplx128(L)^;
//    if IncR = cC128Sz then begin
//      VecSub(s, PCmplx128(R), PCmplx128(R), N);
//      exit;
//    end;

    pEnd := R + N * IncR;
    while R <> pEnd do begin
      with PCmplx128(R)^ do begin
        Re := s.Re - Re;
        Im := s.Im - Im;
      end;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L - R
  if (IncL = cC128Sz) and (IncR = cC128Sz) then begin
    VecSub(PCmplx128(L), PCmplx128(R), PCmplx128(R), N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    with PCmplx128(R)^ do begin
      Re := PCmplx128(L)^.Re - Re;
      Im := PCmplx128(L)^.Im - Im;
    end;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure SubR_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: TCmplx128;
begin
  if IncR = 0 then begin
    // L <- L - R
    s := PCmplx128(R)^;
//    if IncL = cC128Sz then begin
//      VecSub(PCmplx128(L), s, PCmplx128(L), N);
//      exit;
//    end;

    pEnd := L + N * IncL;
    while L <> pEnd do begin
      with PCmplx128(L)^ do begin
        Re := Re - s.Re;
        Im := Im - s.Im;
      end;
      Inc(L, IncL);
    end;

    exit;
  end;

  // L <- L - R
  if (IncL = cC128Sz) and (IncR = cC128Sz) then begin
    VecSub(PCmplx128(L), PCmplx128(R), PCmplx128(L), N);
    exit;
  end;

  pEnd := L + N * IncL;
  while L <> pEnd do begin
    with PCmplx128(L)^ do begin
      Re := Re - PCmplx128(R)^.Re;
      Im := Im - PCmplx128(R)^.Im;
    end;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulL_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: TCmplx128;
    tmpRe: Double;
begin
  if IncL = 0 then begin
    // R <- l * R
    s := PCmplx128(L)^;
    if IncR = cC128Sz then begin
      VecMul(PCmplx128(R), s, PCmplx128(R), N);
      exit;
    end;

    pEnd := R + N * IncR;
    while R <> pEnd do begin
      with PCmplx128(R)^ do begin
        tmpRe := Re;
        Re := s.Re * tmpRe - s.Im * Im;
        Im := s.Re * Im + s.Im * tmpRe;
      end;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L * R
  if (IncL = cC128Sz) and (IncR = cC128Sz) then begin
    VecMul(PCmplx128(L), PCmplx128(R), PCmplx128(R), N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    s := PCmplx128(L)^;
    with PCmplx128(R)^ do begin
      tmpRe := Re;
      Re := s.Re * tmpRe - s.Im * Im;
      Im := s.Re * Im + s.Im * tmpRe;
    end;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulR_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  MulL_C128(N, R, IncR, L, IncL);
end;

procedure DivL_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: TCmplx128;
    d, tmpRe: Double;
begin
  if IncL = 0 then begin
    // R <- l / R
    s := PCmplx128(L)^;
    if IncR = cC128Sz then begin
      VecDiv(s, PCmplx128(R), PCmplx128(R), N);
      exit;
    end;

    pEnd := R + N * IncR;
    while R <> pEnd do begin
      with PCmplx128(R)^ do begin
        d := Re * Re + Im * Im;
        tmpRe := Re;
        Re := (s.Re * tmpRe + s.Im * Im) / d;
        Im := (s.Im * tmpRe - s.Re * Im) / d;
      end;
      Inc(R, IncR);
    end;

    exit;
  end;

  // R <- L / R
  pEnd := R + N * IncR;
  while R <> pEnd do begin
    with PCmplx128(R)^ do begin
      d := Re * Re + Im * Im;
      s := PCmplx128(L)^;
      tmpRe := Re;
      Re := (s.Re * tmpRe + s.Im * Im) / d;
      Im := (s.Im * tmpRe - s.Re * Im) / d;
    end;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure DivR_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: TCmplx128;
    d, tmpRe: Double;
begin
  if IncR = 0 then begin
    // L <- L / r
    s := PCmplx128(R)^;
//    if IncL = cC128Sz then begin
//      VecMul(PCmplx128(L), 1/s, PCmplx128(L), N);
//      exit;
//    end;

    pEnd := L + N * IncL;
    d := s.Re * s.Re + s.Im * s.Im;
    while L <> pEnd do begin
      with PCmplx128(L)^ do begin
        tmpRe := Re;
        Re := (tmpRe * s.Re + Im * s.Im) / d;
        Im := (Im * s.Re - tmpRe * s.Im) / d;
      end;
      Inc(L, IncL);
    end;

    exit;
  end;

  // L <- L / R
  pEnd := L + N * IncL;
  while L <> pEnd do begin
    s := PCmplx128(R)^;
    d := s.Re * s.Re + s.Im * s.Im;
    with PCmplx128(L)^ do begin
      tmpRe := Re;
      Re := (tmpRe * s.Re + Im * s.Im) / d;
      Im := (Im * s.Re - tmpRe * s.Im) / d;
    end;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure DivR_C128_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
    s: Double;
begin
  if IncR = 0 then begin
    // L <- L / r
    s := 1/PDouble(R)^;
    if IncL = cC128Sz then begin
      VecMul(PDouble(L), s, PDouble(L), 2*N);
      exit;
    end;

    pEnd := L + N * IncL;
    while L <> pEnd do begin
      with PCmplx128(L)^ do begin
        Re := s * Re;
        Im := s * Im;
      end;
      Inc(L, IncL);
    end;

    exit;
  end;

  // L <- L / R
  pEnd := L + N * IncL;
  while L <> pEnd do begin
    s := 1/PDouble(R)^;
    with PCmplx128(L)^ do begin
      Re := s * Re;
      Im := s * Im;
    end;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

{$endregion}

procedure AddR_C128_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
begin
  if (IncR = 0) and (IncL = cC128Sz) then begin
    VecAdd(PCmplx128(L), PDouble(R)^, PCmplx128(L), N);
    exit;
  end;

  pEnd := L + N * IncL;
  while L <> pEnd do begin
    PCmplx128(L)^.Re := PCmplx128(L)^.Re + PDouble(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure AddL_F64_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  AddR_C128_F64(N, R, IncR, L, IncL);
end;

procedure SubR_C128_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
begin
  if (IncR = 0) and (IncL = cC128Sz) then begin
    VecSub(PCmplx128(L), PDouble(R)^, PCmplx128(L), N);
    exit;
  end;

  pEnd := L + N * IncL;
  while L <> pEnd do begin
    PCmplx128(L)^.Re := PCmplx128(L)^.Re - PDouble(R)^;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure SubL_F64_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
begin
  if (IncL = 0) and (IncR = cC128Sz) then begin
    VecSub(PDouble(L)^, PCmplx128(R), PCmplx128(R), N);
    exit;
  end;

  pEnd := R + N * IncR;
  while R <> pEnd do begin
    with PCmplx128(R)^ do begin
      Re := PDouble(L)^ - Re;
      Im := -Im;
    end;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulR_C128_F64(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
var pEnd: PByte;
begin
  if (IncR = 0) and (IncL = cC128Sz) then begin
    VecMul(PDouble(L), PDouble(R)^, PDouble(L), 2*N);
    exit;
  end;

  pEnd := L + N * IncL;
  while L <> pEnd do begin
    with PCmplx128(L)^ do begin
      Re := PDouble(R)^ * Re;
      Im := PDouble(R)^ * Im;
    end;
    Inc(L, IncL);
    Inc(R, IncR);
  end;
end;

procedure MulL_F64_C128(N: NativeInt; L: PByte; IncL: NativeInt; R: PByte; IncR: NativeInt);
begin
  MulR_C128_F64(N, R, IncR, L, IncL);
end;

class operator TTensorC128.Implicit(const aArr: INDArray<TCmplx128>): TTensorC128;
begin
  Result.fArr := aArr;
end;

{$ifdef FPC}
class operator TTensorC128.Implicit(const aArr: TTensorC128): INDArray;
begin
  Result := aArr.fArr;
end;
{$endif}

class operator TTensorC128.Implicit(const aArr: TTensorC128): INDArray<TCmplx128>;
begin
  Result := aArr.fArr;
end;

class operator TTensorC128.Add(const A, B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, AddL_C128, AddR_C128);
end;

class operator TTensorC128.Add(const A: TTensorC128; const B: TCmplx128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, AddR_C128);
end;

class operator TTensorC128.Add(const A: TCmplx128; const B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, AddL_C128);
end;

class operator TTensorC128.Add(const A: TTensorC128; const B: Double): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128, Double, TCmplx128>(A.NDA, B, Result.fArr, AddR_C128_F64);
end;

class operator TTensorC128.Add(const A: Double; const B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double, TCmplx128, TCmplx128>(A, B.NDA, Result.fArr, AddL_F64_C128);
end;

class operator TTensorC128.Subtract(const A, B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, SubL_C128, SubR_C128);
end;

class operator TTensorC128.Subtract(const A: TTensorC128; const B: TCmplx128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, SubR_C128);
end;

class operator TTensorC128.Subtract(const A: TCmplx128; const B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, SubL_C128);
end;

class operator TTensorC128.Multiply(const A, B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, MulL_C128, MulR_C128);
end;

class operator TTensorC128.Multiply(const A: TTensorC128; const B: TCmplx128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, MulR_C128);
end;

class operator TTensorC128.Multiply(const A: TCmplx128; const B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, MulL_C128);
end;

class operator TTensorC128.Divide(const A, B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, DivL_C128, DivR_C128);
end;

class operator TTensorC128.Divide(const A: TTensorC128; const B: TCmplx128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, DivR_C128);
end;

class operator TTensorC128.Divide(const A: TCmplx128; const B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(A, B, Result.fArr, DivL_C128);
end;

class operator TTensorC128.Divide(const A: TTensorC128; const B: Double): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128, Double, TCmplx128>(A.NDA, B, Result.fArr, DivR_C128_F64);
end;

class operator TTensorC128.Subtract(const A: TTensorC128; const B: Double): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128, Double, TCmplx128>(A.NDA, B, Result.fArr, SubR_C128_F64);
end;

class operator TTensorC128.Subtract(const A: Double; const B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double, TCmplx128, TCmplx128>(A, B.NDA, Result.fArr, SubL_F64_C128);
end;

class operator TTensorC128.Multiply(const A: TTensorC128; const B: Double): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128, Double, TCmplx128>(A.NDA, B, Result.fArr, MulR_C128_F64);
end;

class operator TTensorC128.Multiply(const A: Double; const B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<Double, TCmplx128, TCmplx128>(A, B.NDA, Result.fArr, MulL_F64_C128);
end;

class operator TTensorC128.Divide(const A: Double; const B: TTensorC128): TTensorC128;
begin
  Result.fArr := nil;
  TNDAUt.Map<TCmplx128>(Cmplx128(A, 0), B.NDA, Result.fArr, DivL_C128);
end;

procedure TTensorC128.Assign(const A: TTensorC128);
begin
  TNDAUt.Fill<TCmplx128>(fArr, A.fArr);
end;

procedure TTensorC128.AddTo(const aArr: TTensorC128);
begin
  TNDAArith.MapR(fArr, aArr.fArr, AddR_C128);
end;

procedure TTensorC128.AddTo(const aValue: TCmplx128);
begin
  TNDAArith.MapR<TCmplx128>(fArr, aValue, AddR_C128);
end;

procedure TTensorC128.SubtractFrom(const aArr: TTensorC128);
begin
  TNDAArith.MapR(fArr, aArr.fArr, SubR_C128);
end;

procedure TTensorC128.SubtractFrom(const aValue: TCmplx128);
begin
  TNDAArith.MapR<TCmplx128>(fArr, aValue, SubR_C128);
end;

procedure TTensorC128.MultiplyBy(const aArr: TTensorC128);
begin
  TNDAArith.MapR(fArr, aArr.fArr, MulR_C128);
end;

procedure TTensorC128.MultiplyBy(const aValue: TCmplx128);
begin
  TNDAArith.MapR<TCmplx128>(fArr, aValue, MulR_C128);
end;

procedure TTensorC128.DivideBy(const aArr: TTensorC128);
begin
  TNDAArith.MapR(fArr, aArr.fArr, DivR_C128);
end;

procedure TTensorC128.DivideBy(const aValue: TCmplx128);
begin
  TNDAArith.MapR<TCmplx128>(fArr, aValue, DivR_C128);
end;

function TTensorC128.GetPart(const aIdx: INDIndexSeq): TTensorC128;
begin
  Result := fArr[aIdx];
end;

procedure TTensorC128.SetPart(const aIdx: INDIndexSeq; const aValue: TTensorC128);
begin
  fArr[aIdx] := aValue;
end;

function TTensorC128.GetShape: TNDAShape;
begin
  Result := fArr.Shape;
end;

{$endregion}

{$region 'ndaAllClose'}

function ndaAllClose(const aA, aB: INDArray<Integer>; aTol: Integer): Boolean;
begin
  Result := TNDAArith.AllClose<Integer>(aA, aB, TNDAArith.iEqCmp, aTol);
end;

function ndaAllClose(const aA, aB: INDArray<Single>; aTol: Single): Boolean;
begin
  Result := TNDAArith.AllClose<Single>(aA, aB, TNDAArith.sEqCmp, aTol);
end;

function ndaAllClose(const aA: INDArray<Single>; aB: Single; aTol: Single): Boolean;
begin
  Result := TNDAArith.AllClose<Single>(aA, aB, TNDAArith.sEqCmp, aTol);
end;

function ndaAllClose(const aA, aB: INDArray<Double>; aTol: Double = cEpsF64): Boolean;
begin
  Result := TNDAArith.AllClose<Double>(aA, aB, TNDAArith.dEqCmp, aTol);
end;

function ndaAllClose(const aA: INDArray<Double>; aB: Double; aTol: Double): Boolean;
begin
  Result := TNDAArith.AllClose<Double>(aA, aB, TNDAArith.dEqCmp, aTol);
end;

{$endregion}

{$region 'ndaAdd'}

function ndaAdd(const aArrays: array of INDArray<Integer>): INDArray<Integer>;
var I, count: Integer;
    arr: TTensorI32;
begin
  count := Length(aArrays);
  Assert(count > 0);
  arr := aArrays[0];
  for I := 1 to count - 1 do
    arr := arr + aArrays[I];
  Result := arr;
end;

function ndaAdd(const aArrays: array of INDArray<Int64>): INDArray<Int64>;
var I, count: Integer;
    arr: TTensorI64;
begin
  count := Length(aArrays);
  Assert(count > 0);
  arr := aArrays[0];
  for I := 1 to count - 1 do
    arr := arr + aArrays[I];
  Result := arr;
end;

function ndaAdd(const aArrays: array of INDArray<Single>): INDArray<Single>;
var I, count: Integer;
    arr: TTensorF32;
begin
  count := Length(aArrays);
  Assert(count > 0);
  arr := aArrays[0];
  for I := 1 to count - 1 do
    arr := arr + aArrays[I];
  Result := arr;
end;

function ndaAdd(const aArrays: array of INDArray<Double>): INDARray<Double>;
var I, count: Integer;
    arr: TTensorF64;
begin
  count := Length(aArrays);
  Assert(count > 0);
  arr := aArrays[0];
  for I := 1 to count - 1 do
    arr := arr + aArrays[I];
  Result := arr;
end;

function ndaAdd(const aArrays: array of INDArray; var aRes: INDArray): Boolean;
var resShape: TNDAShape;
    t: PTypeInfo;
    td: PTypeData;
begin
  Assert(Length(aArrays) > 0);
  Result := False;
  try
    if not CompatibleQ(aArrays, resShape, t) then exit;

    td := GetTypeData(t);
    case t^.Kind of
      tkInteger:
        case td^.OrdType of
//          otULong: aRes := ndaAdd(TNDACon.AsType<Cardinal>(aArrays));
          otSLong: aRes := ndaAdd(TNDAUt.AsType<Integer>(aArrays));
        else
          exit;
        end;

      tkFloat:
        case td^.FloatType  of
          ftSingle: aRes := ndaAdd(TNDAUt.AsType<Single>(aArrays));
          ftDouble: aRes := ndaAdd(TNDAUt.AsType<Double>(aArrays));
        else
          exit;
        end;

      tkInt64:
        if td^.MinInt64Value < 0 then
          aRes := ndaAdd(TNDAUt.AsType<Int64>(aArrays));
//        else
//          aRes := ndaAdd(TNDACon.AsType<UInt64>(aArrays));
    else
      exit;
    end;
    Result := True;
  except
    on ENDAError do begin

    end;
  end;
end;

{$endregion}

{$region 'ndaMultiply'}

function ndaMultiply(const aArrays: array of INDArray<Integer>): INDArray<Integer>;
var I, count: Integer;
    arr: TTensorI32;
begin
  count := Length(aArrays);
  Assert(count > 0);
  arr := aArrays[0];
  for I := 1 to count - 1 do
    arr := arr + aArrays[I];
  Result := arr;
end;

function ndaMultiply(const aArrays: array of INDArray<Int64>): INDArray<Int64>;
var I, count: Integer;
    arr: TTensorI64;
begin
  count := Length(aArrays);
  Assert(count > 0);
  arr := aArrays[0];
  for I := 1 to count - 1 do
    arr := arr * aArrays[I];
  Result := arr;
end;

function ndaMultiply(const aArrays: array of INDArray<Single>): INDArray<Single>;
var I, count: Integer;
    arr: TTensorF32;
begin
  count := Length(aArrays);
  Assert(count > 0);
  arr := aArrays[0];
  for I := 1 to count - 1 do
    arr := arr * aArrays[I];
  Result := arr;
end;

function ndaMultiply(const aArrays: array of INDArray<Double>): INDARray<Double>;
var I, count: Integer;
    arr: TTensorF64;
begin
  count := Length(aArrays);
  Assert(count > 0);
  arr := aArrays[0];
  for I := 1 to count - 1 do
    arr := arr * aArrays[I];
  Result := arr;
end;

function ndaMultiply(const aArrays: array of INDArray; var aRes: INDArray): Boolean;
var resShape: TNDAShape;
    t: PTypeInfo;
    td: PTypeData;
begin
  Assert(Length(aArrays) > 0);
  Result := False;
  try
    if not CompatibleQ(aArrays, resShape, t) then exit;

    td := GetTypeData(t);
    case t^.Kind of
      tkInteger:
        case td^.OrdType of
//          otULong: aRes := ndaMultiply(TNDACon.AsType<Cardinal>(aArrays));
          otSLong: aRes := ndaMultiply(TNDAUt.AsType<Integer>(aArrays));
        else
          exit;
        end;

      tkFloat:
        case td^.FloatType  of
          ftSingle: aRes := ndaMultiply(TNDAUt.AsType<Single>(aArrays));
          ftDouble: aRes := ndaMultiply(TNDAUt.AsType<Double>(aArrays));
        else
          exit;
        end;

      tkInt64:
        if td^.MinInt64Value < 0 then
          aRes := ndaMultiply(TNDAUt.AsType<Int64>(aArrays));
//        else
//          aRes := ndaAdd(TNDACon.AsType<UInt64>(aArrays));
    else
      exit;
    end;
    Result := True;
  except
    on ENDAError do begin

    end;
  end;
end;

{$endregion}

end.
