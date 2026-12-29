unit panda.Nums;

interface

uses
    Math
  , SysUtils
  ;

{$I AsmDefs.inc}

type
  PUInt8 = ^UInt8;
  PUInt16 = ^UInt16;

  TCmplx64 = record
    Re, Im: Single;
    // FPC inlining can overwrite an aliased source field before evaluating the other argument.
    // Keep aliased calls such as z.Init(-z.Im, z.Re) safe under FPC 3.2.2.
    procedure Init(aRe, aIm: Single); {$ifndef FPC}inline;{$endif}
    function Abs: Single; inline;
    function AbsSquare: Single; inline;
    function Conjugate: TCmplx64; inline;
    class operator Implicit(const A: Single): TCmplx64; inline;
    class operator Add(const A, B: TCmplx64): TCmplx64;{$ifndef ASMx64}inline;{$endif}
    class operator Subtract(const A, B: TCmplx64): TCmplx64;{$ifndef ASMx64}inline;{$endif}
    class operator Negative(const A: TCmplx64): TCmplx64;{$ifndef ASMx64}inline;{$endif}
    class operator Multiply(const A, B: TCmplx64): TCmplx64; {$ifdef NoASM}inline;{$endif}
    class operator Divide(const A, B: TCmplx64): TCmplx64;{$ifdef NoASM}inline;{$endif}
    class operator Divide(const A: TCmplx64; B: Single): TCmplx64; inline;
    class operator Equal(const A, B: TCmplx64): Boolean; inline;
    class operator NotEqual(const A, B: TCmplx64): Boolean; inline;
  end;
  PCmplx64 = ^TCmplx64;

  TCmplx128 = record
    Re, Im: Double;
    procedure Init(const aRe, aIm: Double); {$ifndef FPC}inline;{$endif}
    class operator Implicit(const A: Double): TCmplx128; inline;
    class operator Explicit(const A: TCmplx64): TCmplx128; inline;
    class operator Explicit(const A: TCmplx128): TCmplx64; inline;
    function Abs: Double; inline;
    function AbsSquare: Double; inline;
    function Arg: Double; inline;
    function Conjugate: TCmplx128; inline;
    function Reciprocal: TCmplx128; inline;
    function IsZero(const aEpsilon: Double = 0): Boolean; inline;
    function IsExactZero: Boolean; inline;
    class function Zero: TCmplx128; static;
    class function ImUnit: TCmplx128; static;
    class function ReUnit: TCmplx128; static;
    class operator Add(const A, B: TCmplx128): TCmplx128; inline;
    class operator Add(const A: Double; const B: TCmplx128): TCmplx128; inline;
    class operator Subtract(const A, B: TCmplx128): TCmplx128; inline;
    class operator Negative(const A: TCmplx128): TCmplx128; inline;
    class operator Multiply(const A, B: TCmplx128): TCmplx128; inline;
    class operator Multiply(const A: Double; const B: TCmplx128): TCmplx128; inline;
    class operator Divide(const A, B: TCmplx128): TCmplx128;{$ifdef NoASM}inline;{$endif}
    class operator Divide(const A: TCmplx128; const B: Double): TCmplx128; inline;
    class operator Equal(const A, B: TCmplx128): Boolean; inline;
    class operator NotEqual(const A, B: TCmplx128): Boolean; inline;
  end;
  PCmplx128 = ^TCmplx128;

const
  cBoolSz = SizeOf(Boolean);
  cI8Sz   = SizeOf(Int8);
  cI16Sz  = SizeOf(Int16);
  cI32Sz  = SizeOf(Integer);
  cI64Sz  = SizeOf(Int64);
  cNISz   = SizeOf(NativeInt);
  cF32Sz  = SizeOf(Single);
  cF64Sz  = SizeOf(Double);
  cC64Sz  = SizeOf(TCmplx64);
  cC128Sz = SizeOf(TCmplx128);

  MAX_UINT8   = 255;
  MAX_UINT16  = 65535;
  MAX_NAT_INT = High(NativeInt);

const
  cEpsF32 = 2.3841857910156250e-7;  // Power(2, -22)
  cEpsF64 = 2.2204460492503131e-16; // Power(2, -52)
  
  cAbsMaskF32: UInt64 = $7FFFFFFF;
  cAbsMaskF64: UInt64 = $7FFFFFFFFFFFFFFF;
  cSgnMaskF32: UInt64 = $80000000;
  cSgnMaskF64: UInt64 = $8000000000000000;

  cZeroC64:  TCmplx64  = (Re: 0; Im: 0);
  cZeroC128: TCmplx128 = (Re: 0; Im: 0);

function Cmplx64(aRe, aIm: Single): TCmplx64; inline;
function Cmplx(const aRe, aIm: Double): TCmplx128; inline;

const
  Cmplx128: function (const aRe, aIm: Double): TCmplx128 = Cmplx;

const
  cExpMaskF32 = $7F800000;
  cExpMaskF64 = $7FF0000000000000;

function IsFinite(const aValue: Single): Boolean; inline; overload;
function IsFinite(const aValue: Double): Boolean; inline; overload;
function IsFinite(const aValue: TCmplx128): Boolean; inline; overload;

implementation

{$EXCESSPRECISION OFF} // to prevent Single -> Double conversion by x64 compiler

function Cmplx64(aRe, aIm: Single): TCmplx64;
begin
  Result.Re := aRe;
  Result.Im := aIm;
end;

function Cmplx(const aRe, aIm: Double): TCmplx128;
begin
  Result.Re := aRe;
  Result.Im := aIm;
end;

function IsFinite(const aValue: Single): Boolean;
var bits: UInt32 absolute aValue;
begin
//  Result := not (IsNan(aValue) or IsInfinite(aValue));
  Result := ((bits and cExpMaskF32) <> cExpMaskF32);
end;

function IsFinite(const aValue: Double): Boolean;
var bits: UInt64 absolute aValue;
begin
//  Result := not (IsNan(aValue) or IsInfinite(aValue));
  Result := ((bits and cExpMaskF64) <> cExpMaskF64);
end;

function IsFinite(const aValue: TCmplx128): Boolean;
var bits: array [0..1] of UInt64 absolute aValue;
begin
  Result := ((bits[0] and cExpMaskF64) <> cExpMaskF64) and
            ((bits[1] and cExpMaskF64) <> cExpMaskF64);
end;

{$region 'TCmplx64'}

procedure TCmplx64.Init(aRe, aIm: Single);
begin
  Re := aRe;
  Im := aIm;
end;

class operator TCmplx64.Implicit(const A: Single): TCmplx64;
begin
  Result.Re := A;
  Result.Im := 0;
end;

function TCmplx64.Abs: Single;
begin
  Result := Sqrt(Re * Re + Im * Im);
end;

function TCmplx64.AbsSquare: Single;
begin
  Result := Re * Re + Im * Im;
end;

function TCmplx64.Conjugate: TCmplx64;
begin
  Result.Re := Re;
  Result.Im := -Im;
end;

class operator TCmplx64.Add(const A, B: TCmplx64): TCmplx64;
{$if defined(ASMx64)}
asm
  movq xmm0, [rcx]
  movq xmm1, [rdx]
  addps xmm0, xmm1
  movq rax, xmm0
end;
{$else}
begin
  Result.Re := A.Re + B.Re;
  Result.Im := A.Im + B.Im;
end;
{$endif}

class operator TCmplx64.Subtract(const A, B: TCmplx64): TCmplx64;
{$if defined(ASMx64)}
asm
  movq xmm0, [rcx]
  movq xmm1, [rdx]
  subps xmm0, xmm1
  movq rax, xmm0
end;
{$else}
begin
  Result.Re := A.Re - B.Re;
  Result.Im := A.Im - B.Im;
end;
{$endif}

class operator TCmplx64.Negative(const A: TCmplx64): TCmplx64;
{$if defined(ASMx64)}
asm
  xorpd xmm0, xmm0
  movq xmm1, [rcx]
  subps xmm0, xmm1
  movq rax, xmm0
end;
{$else}
begin
  Result.Re := -A.Re;
  Result.Im := -A.Im;
end;
{$endif}

class operator TCmplx64.Multiply(const A, B: TCmplx64): TCmplx64;
{$if defined(ASMx86)}
// EAX <- @A, ECX <- @Result, EDX <- @B
asm
  movq xmm0, [eax]  // xmm0 <- (ar, ai)
  movsldup xmm2, xmm0 // xmm2 <- (ar, ar)
  movshdup xmm3, xmm0 // xmm3 <- (ai, ai)
  movq xmm1, [edx]    // xmm1 <- (br, bi)
  mulps xmm2, xmm1   // xmm2 <- (br*ar, bi*ar)
  mulps xmm3, xmm1   // xmm3 <- (br*ai, bi*ai)
  pshufd xmm3, xmm3, $1 // xmm3 <- (bi*ai, br*ai)
  addsubps xmm2, xmm3 // xmm2 <- a * b
  movq [ecx], xmm2
end;
{$elseif defined(ASMx64)}
asm
  movq xmm0, [rcx]          // xmm0 <- (ar, ai)
  movq xmm1, [rdx]          // xmm1 <- (br, bi)
  pshufd xmm0, xmm0, $50    // xmm0 <- (ar, ar, ai, ai)
  pshufd xmm1, xmm1, $14    // xmm1 <- (br, bi, bi, br)
  mulps xmm0, xmm1          // xmm0 <- (ar*br, ar*bi, ai*bi, ai*br)
  movhlps xmm1, xmm0        // xmm1 <- (ai*bi, ai*br)
  addsubps xmm0, xmm1
  movq rax, xmm0
end;
{$else}
begin
  Result.Re := A.Re * B.Re - A.Im * B.Im;
  Result.Im := A.Im * B.Re + A.Re * B.Im;
end;
{$endif}

class operator TCmplx64.Divide(const A, B: TCmplx64): TCmplx64;
{$if defined(ASMx86)}
// EAX <- @A, ECX <- @Result, EDX <- @B
asm
  movq xmm2, [eax]
  movshdup xmm0, xmm2    // xmm0 <- (ai, ai)
  movsldup xmm2, xmm2    // xmm2 <- (ar, ar)
  movq xmm1, [edx]       // xmm1 <- (br, bi)
  mulps xmm0, xmm1       // xmm0 <- (ai*br, ai*bi)
  pshufd xmm1, xmm1, $1  // xmm1 <- (bi, br)
  mulps xmm2, xmm1       // xmm2 <- (ar*bi, ar*br)
  addsubps xmm0, xmm2    // xmm0 <- (ai*br-ar*bi, ar*br+ai*bi)
  pshufd xmm0, xmm0, $1  // xmm0 <- (ar*br+ai*bi, ai*br-ar*bi)

  mulps xmm1, xmm1       // xmm1 <- (bi^2, br^2)
  pshufd xmm2, xmm1, $1  // xmm2 <- (br^2, bi^2)
  addps xmm1, xmm2       // xmm1 <- (b^2, b^2)
  divps xmm0, xmm1       // xmm0 <- xmm3 / b^2
  movq [ecx], xmm0
end;
{$elseif defined(ASMx64)}
// RCX <- @A, RDX <- @A, RAX <- Result
asm
  movq xmm2, [rcx]
  movshdup xmm0, xmm2    // xmm0 <- (ai, ai)
  movsldup xmm2, xmm2    // xmm2 <- (ar, ar)
  movq xmm1, [rdx]       // xmm1 <- (br, bi)
  mulps xmm0, xmm1       // xmm0 <- (ai*br, ai*bi)
  pshufd xmm1, xmm1, $1  // xmm1 <- (bi, br)
  mulps xmm2, xmm1       // xmm2 <- (ar*bi, ar*br)
  addsubps xmm0, xmm2    // xmm0 <- (ai*br-ar*bi, ar*br+ai*bi)
  pshufd xmm0, xmm0, $1  // xmm0 <- (ar*br+ai*bi, ai*br-ar*bi)

  mulps xmm1, xmm1       // xmm1 <- (bi^2, br^2)
  pshufd xmm2, xmm1, $1  // xmm2 <- (br^2, bi^2)
  addps xmm1, xmm2       // xmm1 <- (b^2, b^2)
  divps xmm0, xmm1       // xmm0 <- xmm3 / b^2
  movq rax, xmm0
end;
{$else}
var absB: Double;
begin
  absB := B.Re * B.Re + B.Im * B.Im;
  Result.Re := (A.Re * B.Re + A.Im * B.Im) / absB;
  Result.Im := (A.Im * B.Re - A.Re * B.Im) / absB;
end;
{$endif}

class operator TCmplx64.Divide(const A: TCmplx64; B: Single): TCmplx64;
begin
  Result.Re := A.Re / B;
  Result.Im := A.Im / B;
end;

class operator TCmplx64.Equal(const A, B: TCmplx64): Boolean;
begin
  Result := Math.IsZero(A.Re - B.Re) and Math.IsZero(A.Im - B.Im);
end;

class operator TCmplx64.NotEqual(const A, B: TCmplx64): Boolean;
begin
  Result := not (Math.IsZero(A.Re - B.Re) and Math.IsZero(A.Im - B.Im));
end;

{$endregion}

{$region 'TCmplx128'}

procedure TCmplx128.Init(const aRe, aIm: Double);
begin
  Re := aRe;
  Im := aIm;
end;

class operator TCmplx128.Implicit(const A: Double): TCmplx128;
begin
  Result.Re := A;
  Result.Im := 0;
end;

class operator TCmplx128.Explicit(const A: TCmplx64): TCmplx128;
begin
  Result.Re := A.Re;
  Result.Im := A.Im;
end;

class operator TCmplx128.Explicit(const A: TCmplx128): TCmplx64;
begin
  Result.Re := A.Re;
  Result.Im := A.Im;
end;

function TCmplx128.Abs: Double;
begin
  Result := Sqrt(Re * Re + Im * Im);
end;

function TCmplx128.AbsSquare: Double;
begin
  Result := Re * Re + Im * Im;
end;

function TCmplx128.Arg: Double;
begin
  Result := ArcTan2(Im, Re)
end;

function TCmplx128.Conjugate: TCmplx128;
begin
  Result.Re := Re;
  Result.Im := -Im;
end;

function TCmplx128.Reciprocal: TCmplx128;
var r: Double;
begin
  r := Re * Re + Im * Im;
  Result.Re := Re / r;
  Result.Im := -Im / r;
end;

function TCmplx128.IsZero(const aEpsilon: Double): Boolean;
begin
  Result := Math.IsZero(Self.Re, aEpsilon) and Math.IsZero(Self.Im, aEpsilon);
end;

function TCmplx128.IsExactZero: Boolean;
begin
  Result := (Re = 0) and (Im = 0);
end;

class function TCmplx128.Zero: TCmplx128;
begin
  with Result do begin
    Re := 0;
    Im := 0;
  end;
end;

class function TCmplx128.ImUnit: TCmplx128;
begin
  with Result do begin
    Re := 0;
    Im := 1;
  end;
end;

class function TCmplx128.ReUnit: TCmplx128;
begin
  with Result do begin
    Re := 1;
    Im := 0;
  end;
end;

class operator TCmplx128.Add(const A, B: TCmplx128): TCmplx128;
begin
  Result.Re := A.Re + B.Re;
  Result.Im := A.Im + B.Im;
end;

class operator TCmplx128.Add(const A: Double; const B: TCmplx128): TCmplx128;
begin
  Result.Re := A + B.Re;
  Result.Im := B.Im;
end;

class operator TCmplx128.Subtract(const A, B: TCmplx128): TCmplx128;
begin
  Result.Re := A.Re - B.Re;
  Result.Im := A.Im - B.Im;
end;

class operator TCmplx128.Negative(const A: TCmplx128): TCmplx128;
begin
  Result.Re := -A.Re;
  Result.Im := -A.Im;
end;

class operator TCmplx128.Multiply(const A, B: TCmplx128): TCmplx128;
begin
  Result.Re := A.Re * B.Re - A.Im * B.Im;
  Result.Im := A.Im * B.Re + A.Re * B.Im;
end;

class operator TCmplx128.Multiply(const A: Double; const B: TCmplx128): TCmplx128;
begin
  Result.Re := A * B.Re;
  Result.Im := A * B.Im;
end;

class operator TCmplx128.Divide(const A, B: TCmplx128): TCmplx128;
{$if defined(ASMx86)}
// EAX <- @A, ECX <- @Result, EDX <- @B
asm
  movddup xmm2, [eax]       // xmm2 <- (ar, ar)
  movddup xmm0, [eax + 8]   // xmm0 <- (ai, ai)
  movupd xmm1, [edx]        // xmm1 <- (br, bi)
  mulpd xmm0, xmm1          // xmm0 <- (ai*br, ai*bi)
  pshufd xmm1, xmm1, $4e    // xmm1 <- (bi, br)
  mulpd xmm2, xmm1          // xmm2 <- (ar*bi, ar*br)
  addsubpd xmm0, xmm2       // xmm0 <- (ai*br-ar*bi, ar*br+ai*bi)
  pshufd xmm0, xmm0, $4e    // xmm0 <- (ar*br+ai*bi, ai*br-ar*bi)

  mulpd xmm1, xmm1
  movhlps xmm2, xmm1
  addsd xmm1, xmm2
  movlhps xmm1, xmm1
  divpd xmm0, xmm1          // xmm3 <- xmm0 / b^2
  movupd [ecx], xmm0
end;
{$elseif defined(ASMx64)}
// RCX <- @Result, RDX <- @A, R8 <- @B
asm
  movddup xmm2, [rdx]       // xmm2 <- (ar, ar)
  movddup xmm0, [rdx + 8]   // xmm0 <- (ai, ai)
  movupd xmm1, [r8]         // xmm1 <- (br, bi)
  mulpd xmm0, xmm1          // xmm0 <- (ai*br, ai*bi)
  pshufd xmm1, xmm1, $4e    // xmm1 <- (bi, br)
  mulpd xmm2, xmm1          // xmm2 <- (ar*bi, ar*br)
  addsubpd xmm0, xmm2       // xmm0 <- (ai*br-ar*bi, ar*br+ai*bi)
  pshufd xmm0, xmm0, $4e    // xmm0 <- (ar*br+ai*bi, ai*br-ar*bi)

  mulpd xmm1, xmm1
  movhlps xmm2, xmm1
  addsd xmm1, xmm2
  movlhps xmm1, xmm1
  divpd xmm0, xmm1          // xmm0 <- xmm3 / b^2
  movupd [rcx], xmm0
end;
{$else}
var absB: Double;
begin
  absB := B.Re * B.Re + B.Im * B.Im;
  Result.Re := (A.Re * B.Re + A.Im * B.Im) / absB;
  Result.Im := (A.Im * B.Re - A.Re * B.Im) / absB;
end;
{$endif}

class operator TCmplx128.Divide(const A: TCmplx128; const B: Double): TCmplx128;
begin
  Result.Re := A.Re / B;
  Result.Im := A.Im / B;
end;

class operator TCmplx128.Equal(const A, B: TCmplx128): Boolean;
begin
  Result := Math.IsZero(A.Re - B.Re) and Math.IsZero(A.Im - B.Im);
end;

class operator TCmplx128.NotEqual(const A, B: TCmplx128): Boolean;
begin
  Result := not (Math.IsZero(A.Re - B.Re) and Math.IsZero(A.Im - B.Im));
end;

{$endregion}

end.
