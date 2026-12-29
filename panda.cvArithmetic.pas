unit panda.cvArithmetic;

interface

{$ifdef FPC}
  {$stackframes on}
{$endif}

uses
    panda.Nums
  ;

//{$define NoASM}

{$I AsmDefs.inc}

procedure VecAdd(pA, pB, pRes: PUInt16; aCount: NativeInt); overload;
procedure VecAdd(pA, pB, pRes: PInteger; aCount: NativeInt); overload;
procedure VecAdd(pA, pB, pRes: PSingle; aCount: NativeInt); overload;
procedure VecAdd(pA, pB, pRes: PDouble; aCount: NativeInt); overload;
procedure VecAdd(pA, pB, pRes: PCmplx128; aCount: NativeInt); inline; overload;
procedure VecAdd(pA: PSingle; B: Single; pRes: PSingle; aCount: NativeInt); overload;
procedure VecAdd(pA: PDouble; const B: Double; pRes: PDouble; aCount: NativeInt); overload;
procedure VecAdd(pA: PCmplx128; const B: TCmplx128; pRes: PCmplx128; aCount: NativeInt); overload;
procedure VecAdd(pA: PCmplx128; const B: Double; pRes: PCmplx128; aCount: NativeInt); overload;

// pA^ <- pA^ + pB^
procedure VecAddInPlace(pA, pB: PDouble; aAStep, aBStep, aCount: NativeInt); overload;
procedure VecAddInPlace(pA, pB: PSingle; aAStep, aBStep, aCount: NativeInt); overload;

// pRes^ <- pA^ - pB^
procedure VecSub(pA, pB, pRes: PUInt16; aCount: NativeInt); overload;
procedure VecSub(pA, pB, pRes: PInteger; aCount: NativeInt); overload;
procedure VecSub(pA, pB, pRes: PDouble; aCount: NativeInt); overload;
procedure VecSub(pA, pB, pRes: PSingle; aCount: NativeInt); overload;
procedure VecSub(pA, pB, pRes: PCmplx128; aCount: NativeInt); inline; overload;
procedure VecSub(pA: PDouble; const B: Double; pRes: PDouble; aCount: NativeInt); overload;
procedure VecSub(pA: PSingle; B: Single; pRes: PSingle; aCount: NativeInt); overload;
procedure VecSub(A: Single; pB: PSingle; pRes: PSingle; aCount: NativeInt); overload;
procedure VecSub(pA: PCmplx128; const B: Double; pRes: PCmplx128; aCount: NativeInt); overload;
procedure VecSub(const A: Double; pB, pRes: PCmplx128; aCount: NativeInt); overload;

// pA^ <- pA^ - pB^
procedure VecSubInPlace(pA, pB: PDouble; aAStep, aBStep, aCount: NativeInt); overload;
procedure VecSubInPlace(pA, pB: PSingle; aAStep, aBStep, aCount: NativeInt); overload;

procedure VecNeg(pA, pRes: PDouble; aCount: NativeInt); overload;
procedure VecNeg(pA, pRes: PSingle; aCount: NativeInt); overload;

procedure VecAbs(pA, pRes: PDouble; aCount: NativeInt); overload;
procedure VecAbs(pA, pRes: PSingle; aCount: NativeInt); overload;
procedure VecAbs(pA: PCmplx128; pRes: PDouble; aCount: NativeInt); overload;

procedure VecMul(pA, pB, pRes: PSingle; aCount: NativeInt); overload;
procedure VecMul(pA, pB, pRes: PDouble; aCount: NativeInt); overload;
procedure VecMul(pA, pB, pRes: PCmplx64; aCount: NativeInt); overload;
procedure VecMul(pA, pB, pRes: PCmplx128; aCount: NativeInt); overload;
procedure VecMul(pA: PSingle; B: Single; pRes: PSingle; aCount: NativeInt); overload;
procedure VecMul(pA: PDouble; const B: Double; pRes: PDouble; aCount: NativeInt); overload;
procedure VecMul(pA: PCmplx64; const B: TCmplx64; pRes: PCmplx64; aCount: NativeInt); overload;
procedure VecMul(pA: PCmplx128; const B: TCmplx128; pRes: PCmplx128; aCount: NativeInt); overload;

procedure VecDiv(pA, pB, pRes: PSingle; aCount: NativeInt); overload;
procedure VecDiv(pA, pB, pRes: PCmplx128; aCount: NativeInt); overload;
procedure VecDiv(const A: TCmplx128; pB, pRes: PCmplx128; aCount: NativeInt); overload;

procedure VecAddWithSat(pA, pB, pRes: PUInt8; aCount: NativeInt); overload;
procedure VecAddWithSat(pA, pB, pRes: PUInt16; aCount: NativeInt); overload;
procedure VecAddWithSat(pA: PUInt8; B: UInt8; pRes: PUInt8; aCount: NativeInt); overload;
procedure VecAddWithSat(pA: PUInt16; B: UInt16; pRes: PUInt16; aCount: NativeInt); overload;

procedure VecSubWithSat(pA, pB, pRes: PUInt8; aCount: NativeInt); overload;
procedure VecSubWithSat(pA, pB, pRes: PUInt16; aCount: NativeInt); overload;
procedure VecSubWithSat(pA: PUInt8; B: UInt8; pRes: PUInt8; aCount: NativeInt); overload;
procedure VecSubWithSat(pA: PUInt16; B: UInt16; pRes: PUInt16; aCount: NativeInt); overload;

// bitwise bit oprations
procedure VecAnd(pA, pB, pRes: PByte; aCount: NativeInt); overload;
procedure VecOr(pA, pB, pRes: PByte; aCount: NativeInt); overload;
procedure VecXor(pA, pB, pRes: PByte; aCount: NativeInt); overload;
procedure VecNot(pA, pRes: PByte; aCount: NativeInt); overload;

procedure VecBoolNot(pA, pRes: PByte; aCount: NativeInt); overload;

function SatAdd_U8(a, b: UInt8): UInt8; inline;
function SatSub_U8(a, b: UInt8): UInt8; inline;

function Min_2U8(a, b: UInt8): UInt8; inline;
function Min_3U8(a, b, c: UInt8): UInt8; inline;
function Min_4U8(a, b, c, d: UInt8): UInt8; inline;
function Min_NU8(pA: PUInt8; N: NativeInt): UInt8;

function Max_2U8(a, b: UInt8): UInt8; inline;
function Max_NU8(pA: PUInt8; N: NativeInt): UInt8;

procedure VecMin(pA, pB, pRes: PUInt8; aCount: NativeInt); overload;
procedure VecMin(pA, pB, pRes: PDouble; aCount: NativeInt); overload;

procedure VecMax(pA, pB, pRes: PUInt8; aCount: NativeInt); overload;
procedure VecMax(pA, pB, pRes: PDouble; aCount: NativeInt); overload;
procedure VecMax(A: Single; pB, pRes: PSingle; aCount: NativeInt); overload;
procedure VecMax(pA, pB, pRes: PSingle; aCount: NativeInt); overload;

procedure VecMinMax(pA, pB, pMin, pMax: PUInt8; aCount: NativeInt); overload;
procedure VecMinMax(pA, pB, pMin, pMax: PUInt16; aCount: NativeInt); overload;

procedure VecClip(pX: PSingle; aCount: NativeInt; const aMin, aMax: Single); overload;

// X <- a * X
procedure sscal(pX: PSingle; aCount: NativeInt; a: Single);
procedure dscal(pX: PDouble; aCount: NativeInt; a: Double);

// Y <- X
procedure scopy(pX, pY: PSingle; aCount, XStep, YStep: NativeInt);
procedure dcopy(pX, pY: PDouble; aCount, XStep, YStep: NativeInt);

/// <remarks> <c> Y <- a * X + Y </c> </remarks>
procedure axpy(const a: Double; pX, pY: PDouble; aCount: NativeInt); overload;
procedure axpy(const a: Single; pX, pY: PSingle; aCount: NativeInt); overload;
procedure axpy(const a: TCmplx128; pX, pY: PCmplx128; aCount: NativeInt); overload;

procedure dot(pX, pY: PSingle; aCount: NativeInt; out aRes: Single); overload;
procedure dot(pX, pY: PDouble; aCount: NativeInt; out aRes: Double); overload;
procedure dot(pX, pY: PCmplx128; aCount: NativeInt; out aRes: TCmplx128); overload;

function sdot(aN: NativeInt; pX: PByte; aXInc: NativeInt; pY: PByte; aYInc: NativeInt): Single;
function ddot(aN: NativeInt; pX: PByte; aXInc: NativeInt; pY: PByte; aYInc: NativeInt): Double;

/// <summary> Computes four dot products, sharing the input vector loads. </summary>
/// <remarks>
/// D00 = dot(pR00, pR10), D01 = dot(pR00, pR11),
/// D10 = dot(pR01, pR10), D11 = dot(pR01, pR11), each over aCount doubles.
/// A zero count returns four zeros without reading the input vectors.
/// </remarks>
/// <exception cref="EArgumentOutOfRangeException"> aCount is negative. </exception>
procedure dot2x2(pR00, pR01, pR10, pR11: PDouble; aCount: NativeInt;
  out D00, D01, D10, D11: Double); overload;

procedure Differences(pX, pRes: PDouble; aCount: NativeInt); overload;
procedure Differences(pX, pRes: PSingle; aCount: NativeInt); overload;
procedure Differences(pX, pRes: PDouble; aXStep, aResStep, aCount: NativeInt); overload;
procedure Differences(pX, pRes: PSingle; aXStep, aResStep, aCount: NativeInt); overload;

// pRes <- (pX - pY)^2
procedure SQDiffs(pX, pY, pRes: PDouble; aCount: NativeInt); overload;
procedure SQDiffs(pX, pY, pRes: PSingle; aCount: NativeInt); overload;

function SquaredEuclideanDistance(pX, pY: PDouble; aCount: NativeInt): Double; overload;
function SquaredEuclideanDistance(pX, pY: PSingle; aCount: NativeInt): Single; overload;

function NormL1(pX: PDouble; aCount: NativeInt): Double; overload;
function NormL2(pX: PDouble; aCount: NativeInt): Double; overload;
function NormLInf(pX: PDouble; aCount: NativeInt): Double; overload;
function Norm(pX: PDouble; aCount: NativeInt; p: Double = 2): Double; overload;
function Norm(const X: TArray<Double>; p: Double = 2): Double; overload;

function NormL1(pX: PSingle; aCount: NativeInt): Single; overload;
function NormL2(pX: PSingle; aCount: NativeInt): Single; overload;
function NormLInf(pX: PSingle; aCount: NativeInt): Single; overload;
function Norm(pX: PSingle; aCount: NativeInt; p: Single = 2): Single; overload;
function Norm(const X: TArray<Single>; p: Single = 2): Single; overload;


{$region 'exception helpers'}

// If exceptions are called from x64 assembler function
// then it is necessary to adjust stack by sub rsp, 40 (32 bytes shadow space
// and 8 bytes to stack alignement because of the return address).
// example:
//
//  test rcx, rcx
//  jns @begin
//  sub rsp, 40
//  call RaiseException
//  @begin:
//  ...

procedure RaiseNegativeLength;
procedure RaiseNotPositiveLength;

{$endregion}

var
  cUnrollThreshold: NativeInt = 1000;

implementation

{$EXCESSPRECISION OFF} // to prevent Single -> Double conversion by x64 compiler

uses
    Math
  , SysUtils
  ;

procedure RaiseNegativeLength;
begin
  raise EArgumentOutOfRangeException.Create('Length is less than zero.');
end;

procedure RaiseNotPositiveLength;
begin
  raise EArgumentOutOfRangeException.Create('Length is not positive.');
end;

procedure _dup_I8_xmm0(value: UInt8);
asm
  mov dl, al
  shl edx, 8
  mov dl, al
  mov ax, dx
  shl eax, 16
  mov ax, dx
  mov [esp - 4], eax
  mov [esp - 8], eax
  movddup xmm0, [esp - 8]
end;

procedure _dup_I8_xmm1(value: UInt8);
asm
  mov dl, al
  shl edx, 8
  mov dl, al
  mov ax, dx
  shl eax, 16
  mov ax, dx
  mov [esp - 4], eax
  mov [esp - 8], eax
  movddup xmm1, [esp - 8]
end;

procedure _dup_I8_xmm2(value: UInt8);
asm
  mov dl, al
  shl edx, 8
  mov dl, al
  mov ax, dx
  shl eax, 16
  mov ax, dx
  mov [esp - 4], eax
  mov [esp - 8], eax
  movddup xmm2, [esp - 8]
end;

procedure _dup_I16_xmm0(value: UInt16);
asm
  mov dx, ax
  shl eax, 16
  mov ax, dx
  mov [esp - 4], eax
  mov [esp - 8], eax
  movddup xmm0, [esp - 8]
end;

procedure _dup_I16_xmm1(value: UInt16);
asm
  mov dx, ax
  shl eax, 16
  mov ax, dx
  mov [esp - 4], eax
  mov [esp - 8], eax
  movddup xmm1, [esp - 8]
end;

procedure VecAdd(pA, pB, pRes: PUInt16; aCount: NativeInt);
{$if defined(ASMx64)}
//RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r10, 4
  jz @rest
@L:
{$ifdef AVX}
  vmovdqu ymm0, [rcx]
  vmovdqu ymm1, [rdx]
  vpaddw ymm0, ymm0, ymm1
  vmovdqu [r8], ymm0
  add rcx, 32
  add rdx, 32
  add r8, 32
{$else}
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  paddw xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16

  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  paddw xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
{$endif}
  dec r10
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r9, 15
  jz @end
@Lrest:
  mov ax, [rcx]
  add ax, [rdx]
  mov word ptr [r8], ax
  add rcx, 2
  add rdx, 2
  add r8, 2
  dec r9
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * SizeOf(UInt16);
  while PByte(pA) < pEnd do begin
    pRes^ := pA^ + pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecAdd(pA, pB, pRes: PInteger; aCount: NativeInt);
{$if defined(ASMx64)}
//RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r10, 3
  jz @rest
@L:
{$ifdef AVX}
  vmovdqu ymm0, [rcx]
  vmovdqu ymm1, [rdx]
  vpaddd ymm0, ymm0, ymm1
  vmovdqu [r8], ymm0
  add rcx, 32
  add rdx, 32
  add r8, 32
{$else}
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  paddd xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16

  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  paddd xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
{$endif}
  dec r10
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r9, 7
  jz @end
@Lrest:
  mov rax, [rcx]
  add rax, [rdx]
  mov [r8], rax
  add rcx, 4
  add rdx, 4
  add r8, 4
  dec r9
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * SizeOf(Integer);
  while PByte(pA) < pEnd do begin
    pRes^ := pA^ + pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecAdd(pA, pB, pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  //EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 2
  jz @rest
@L:
  movups xmm0, [eax]
  movups xmm1, [edx]
  addps xmm0, xmm1
  movups [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @L

@rest:
  mov ecx, [ebp + 8]
  and ecx, 3
  jz @end
@Lrest:
  movd xmm0, [eax]
  movd xmm1, [edx]
  addss xmm0, xmm1
  movd [edi], xmm0
  add eax, 4
  add edx, 4
  add edi, 4
  dec ecx
  jnz @Lrest
@end:
  pop edi
end;
{$elseif defined(ASMx64)}
asm
  //RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
  mov rax, rcx // RAX <- pA
  mov rcx, r9
  shr rcx, 2
  jz @rest
@L:
  movups xmm0, [rax]
  movups xmm1, [rdx]
  addps xmm0, xmm1
  movups [r8], xmm0
  add rax, 16
  add rdx, 16
  add r8, 16
  dec rcx
  jnz @L

@rest:
  mov rcx, r9
  and rcx, 3
  jz @end
@Lrest:
  movd xmm0, [rax]
  movd xmm1, [rdx]
  addss xmm0, xmm1
  movd [r8], xmm0
  add rax, 4
  add rdx, 4
  add r8, 4
  dec rcx
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF32Sz;
  while PByte(pA) < pEnd do begin
    pRes^  := pA^ + pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecAdd(pA, pB, pRes: PDouble; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 1
  jz @rest
@Loop:
  movupd xmm0, [eax]
  movupd xmm1, [edx]
  addpd xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @Loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 1
  jz @end
  movq xmm0, [eax]
  movq xmm1, [edx]
  addsd xmm0, xmm1
  movq [edi], xmm0
@end:
  pop edi
end;
{$elseif defined(ASMx64)}
asm
  //RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
  mov rax, rcx // RAX <- pA
  mov rcx, r9
  shr rcx, 1
  jz @rest
@Loop:
  movupd xmm0, [rax]
  movupd xmm1, [rdx]
  addpd xmm0, xmm1
  movupd [r8], xmm0
  add rax, 16
  add rdx, 16
  add r8, 16
  dec rcx
  jnz @Loop

@rest:
  mov rcx, r9
  and rcx, 1
  jz @end
  movq xmm0, [rax]
  movq xmm1, [rdx]
  addsd xmm0, xmm1
  movq [r8], xmm0
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF64Sz;
  while PByte(pA) < pEnd do begin
    pRes^  := pA^ + pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecAdd(pA, pB, pRes: PCmplx128; aCount: NativeInt);
begin
  VecAdd(PDouble(pA), PDouble(pB), PDouble(pRes), 2 * aCount);
end;

procedure VecAdd(pA: PSingle; B: Single; pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  //EAX <- pA, EDX <- pRes, ECX <- aCount, [EBP + 8] <- B
  movd xmm1, [ebp + 8]
  movss xmm0, xmm1
  shufps xmm1, xmm0, 0  //xmm1 <- 4 x B
  mov [ebp + 8], ecx
  shr ecx, 2
  jz @rest
@L:
  movups xmm0, [eax]
  addps xmm0, xmm1
  movups [edx], xmm0
  add eax, 16
  add edx, 16
  dec ecx
  jnz @L

@rest:
  mov ecx, [ebp + 8]
  and ecx, 3
  jz @end
@Lrest:
  movd xmm0, [eax]
  addss xmm0, xmm1
  movd [edx], xmm0
  add eax, 4
  add edx, 4
  dec ecx
  jnz @Lrest
@end:
end;
{$elseif defined(ASMx64)}
asm
  //RCX <- pA, XMM1 <- B, R8 <- pRes, R9 <- aCount
  movss xmm0, xmm1
  shufps xmm1, xmm0, 0  //xmm1 <- 4 x B
  mov rax, rcx // RAX <- pA
  mov rdx, r8  // RDX <- pRes
  mov rcx, r9
  shr rcx, 2
  jz @rest
@L:
  movups xmm0, [rax]
  addps xmm0, xmm1
  movups [rdx], xmm0
  add rax, 16
  add rdx, 16
  dec rcx
  jnz @L

@rest:
  mov rcx, r9
  and rcx, 3
  jz @end
@Lrest:
  movd xmm0, [rax]
  addss xmm0, xmm1
  movd [rdx], xmm0
  add rax, 4
  add rdx, 4
  dec rcx
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * SizeOf(Single);
  while PByte(pA) < pEnd do begin
    pRes^  := pA^ + B;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecAdd(pA: PDouble; const B: Double; pRes: PDouble; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  //EAX <- pA, EDX <- pRes, ECX <- aCount, [EBP + 8] <- B
  movddup xmm1, [ebp + 8]
  mov [ebp + 8], ecx
  shr ecx, 1
  jz @rest
@Loop:
  movupd xmm0, [eax]
  addpd xmm0, xmm1
  movupd [edx], xmm0
  add eax, 16
  add edx, 16
  dec ecx
  jnz @Loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 1
  jz @end
  movq xmm0, [eax]
  addsd xmm0, xmm1
  movq [edx], xmm0
@end:
end;
{$elseif defined(ASMx64)}
asm
  //RCX <- pA, XMM1 <- B, R8 <- pRes, R9 <- aCount
  movddup xmm1, xmm1
  mov rax, rcx // RAX <- pA
  mov rdx, r8  // RDX <- pRes
  mov rcx, r9
  shr rcx, 1
  jz @rest
@Loop:
  movupd xmm0, [rax]
  addpd xmm0, xmm1
  movupd [rdx], xmm0
  add rax, 16
  add rdx, 16
  dec rcx
  jnz @Loop

@rest:
  mov rcx, r9
  and rcx, 1
  jz @end
  movq xmm0, [rax]
  addsd xmm0, xmm1
  movq [rdx], xmm0
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * SizeOf(Double);
  while PByte(pA) < pEnd do begin
    pRes^  := pA^ + B;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecAdd(pA: PCmplx128; const B: TCmplx128; pRes: PCmplx128; aCount: NativeInt);
{$if defined(ASMx64)}
//RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  test r9, r9
  jz @end
  movupd xmm1, [rdx]
@L:
  movupd xmm0, [rcx]
  addpd xmm0, xmm1
  movupd [r8], xmm0
  add rcx, 16
  add r8, 16
  dec r9
  jnz @L
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * SizeOf(TCmplx128);
  while PByte(pA) < pEnd do begin
    with pRes^ do begin
      Re := pA^.Re + B.Re;
      Im := pA^.Im + B.Im;
    end;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecAdd(pA: PCmplx128; const B: Double; pRes: PCmplx128; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  test ecx, ecx
  jz @end
  movsd xmm1, [ebp + 8]
@L:
  movupd xmm0, [eax]
  addsd xmm0, xmm1
  movupd [edx], xmm0
  add eax, 16
  add edx, 16
  dec ecx
  jnz @L
@end:
end;
{$elseif defined(ASMx64)}
asm
  test r9, r9
  jz @end
@L:
  movupd xmm0, [rcx]
  addsd xmm0, xmm1
  movupd [r8], xmm0
  add rcx, 16
  add r8, 16
  dec r9
  jnz @L
@end:
end;
{$else}
var pEnd: PByte;
    value: TCmplx128;
begin
  pEnd := PByte(pA) + aCount * cC128Sz;
  while PByte(pA) < pEnd do begin
    value := pA^;
    value.Re := value.Re + B;
    pRes^ := value;
    Inc(pA);
    Inc(pRes);
  end;
end;
{$endif}

procedure VecAddInPlace(pA, pB: PDouble; aAStep, aBStep, aCount: NativeInt);
var pEnd, pEndu: PByte;
begin
  pEnd := PByte(pA) + aCount * aAStep * cF64Sz;
  if aCount > cUnrollThreshold then begin
    pEndu := PByte(pA) + (aCount and (not NativeInt(3))) * aAStep * cF64Sz;
    while PByte(pA) <> pEndu do begin
      pA^ := pA^ + pB^;
      Inc(pA, aAStep);
      Inc(pB, aBStep);
      pA^ := pA^ + pB^;
      Inc(pA, aAStep);
      Inc(pB, aBStep);
      pA^ := pA^ + pB^;
      Inc(pA, aAStep);
      Inc(pB, aBStep);
      pA^ := pA^ + pB^;
      Inc(pA, aAStep);
      Inc(pB, aBStep);
    end;
  end;
  while PByte(pA) <> pEnd do begin
    pA^ := pA^ + pB^;
    Inc(pA, aAStep);
    Inc(pB, aBStep);
  end;
end;

procedure VecAddInPlace(pA, pB: PSingle; aAStep, aBStep, aCount: NativeInt);
var pEnd, pEndu: PByte;
begin
  pEnd := PByte(pA) + aCount * aAStep * cF32Sz;
  if aCount > cUnrollThreshold then begin
    pEndu := PByte(pA) + (aCount and (not NativeInt(3))) * aAStep * cF32Sz;
    while PByte(pA) <> pEndu do begin
      pA^ := pA^ + pB^;
      Inc(pA, aAStep);
      Inc(pB, aBStep);
      pA^ := pA^ + pB^;
      Inc(pA, aAStep);
      Inc(pB, aBStep);
      pA^ := pA^ + pB^;
      Inc(pA, aAStep);
      Inc(pB, aBStep);
      pA^ := pA^ + pB^;
      Inc(pA, aAStep);
      Inc(pB, aBStep);
    end;
  end;
  while PByte(pA) <> pEnd do begin
    pA^ := pA^ + pB^;
    Inc(pA, aAStep);
    Inc(pB, aBStep);
  end;
end;

procedure VecSub(pA, pB, pRes: PUInt16; aCount: NativeInt);
{$if defined(ASMx64)}
//RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r10, 4
  jz @rest
@L:
{$ifdef AVX}
  vmovdqu ymm0, [rcx]
  vmovdqu ymm1, [rdx]
  vpsubw ymm0, ymm0, ymm1
  vmovdqu [r8], ymm0
  add rdx, 32
  add rcx, 32
  add r8, 32
{$else}
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  psubw xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16

  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  psubw xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
{$endif}
  dec r10
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r9, 15
  jz @end
@Lrest:
  mov ax, [rcx]
  sub ax, [rdx]
  mov word ptr [r8], ax
  add rcx, 2
  add rdx, 2
  add r8, 2
  dec r9
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * SizeOf(UInt16);
  while PByte(pA) < pEnd do begin
    pRes^ := pA^ - pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecSub(pA, pB, pRes: PInteger; aCount: NativeInt);
{$if defined(ASMx64)}
//RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r10, 3
  jz @rest
@L:
{$ifdef AVX}
  vmovdqu ymm0, [rcx]
  vmovdqu ymm1, [rdx]
  vpsubd ymm0, ymm0, ymm1
  vmovdqu [r8], ymm0
  add rdx, 32
  add rcx, 32
  add r8, 32
{$else}
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  psubd xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16

  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  psubd xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
{$endif}
  dec r10
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r9, 7
  jz @end
@Lrest:
  mov rax, [rcx]
  sub rax, [rdx]
  mov [r8], rax
  add rcx, 4
  add rdx, 4
  add r8, 4
  dec r9
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * SizeOf(Integer);
  while PByte(pA) < pEnd do begin
    pRes^ := pA^ + pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecSub(pA, pB, pRes: PDouble; aCount: NativeInt);
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF64Sz;
  while PByte(pA) < pEnd do begin
    pRes^ := pA^ - pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;

procedure VecSub(pA, pB, pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  //EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 3
  jz @rest
@L:
  movups xmm0, [eax]
  movups xmm1, [edx]
  subps xmm0, xmm1
  movups [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  movups xmm0, [eax]
  movups xmm1, [edx]
  subps xmm0, xmm1
  movups [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @L

@rest:
  mov ecx, [ebp + 8]
  and ecx, 7
  jz @end
@Lrest:
  movd xmm0, [eax]
  movd xmm1, [edx]
  subss xmm0, xmm1
  movd [edi], xmm0
  add eax, 4
  add edx, 4
  add edi, 4
  dec ecx
  jnz @Lrest
@end:
  pop edi
end;
{$elseif defined(ASMx64)}
asm
  //RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
  mov rax, rcx // RAX <- pA
  mov rcx, r9  // RCX <- aCount
  shr rcx, 3
  jz @rest

@L:
{$ifdef AVX}
  vmovups ymm0, [rax]
  vmovups ymm1, [rdx]
  vsubps ymm0, ymm0, ymm1
  vmovups [r8], ymm0
  add rax, 32
  add rdx, 32
  add r8, 32
{$else}
  movups xmm0, [rax]
  movups xmm1, [rdx]
  subps xmm0, xmm1
  movups [r8], xmm0
  add rax, 16
  add rdx, 16
  add r8, 16
  movups xmm0, [rax]
  movups xmm1, [rdx]
  subps xmm0, xmm1
  movups [r8], xmm0
  add rax, 16
  add rdx, 16
  add r8, 16
{$endif}
  dec rcx
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  mov rcx, r9
  and rcx, 7
  jz @end

@Lrest:
  movd xmm0, [rax]
  movd xmm1, [rdx]
  subss xmm0, xmm1
  movd [r8], xmm0
  add rax, 4
  add rdx, 4
  add r8, 4
  dec rcx
  jnz @Lrest

@end:
end;
{$else}
var pEnd, pEndu: PByte;
begin
  pEnd := PByte(pA) + aCount * SizeOf(Single);
  if aCount > cUnrollThreshold then begin
    pEndu := PByte(pA) + (aCount and (not NativeInt(3))) * cF32Sz;
    while PByte(pA) < pEndu do begin
      pRes^ := pA^ - pB^;
      Inc(pRes);
      Inc(pA);
      Inc(pB);
      pRes^ := pA^ - pB^;
      Inc(pRes);
      Inc(pA);
      Inc(pB);
      pRes^ := pA^ - pB^;
      Inc(pRes);
      Inc(pA);
      Inc(pB);
      pRes^ := pA^ - pB^;
      Inc(pRes);
      Inc(pA);
      Inc(pB);
    end;
  end;
  while PByte(pA) < pEnd do begin
    pRes^ := pA^ - pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecSub(pA: PDouble; const B: Double; pRes: PDouble; aCount: NativeInt);
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * SizeOf(Double);
  while PByte(pA) < pEnd do begin
    pRes^ := pA^ - B;
    Inc(pRes);
    Inc(pA);
  end;
end;

procedure VecSub(pA, pB, pRes: PCmplx128; aCount: NativeInt);
begin
  VecSub(PDouble(pA), PDouble(pB), PDouble(pRes), 2 * aCount);
end;

procedure VecSub(pA: PSingle; B: Single; pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx64)}
asm
  //RCX <- pA, XMM1 <- B, R8 <- pRes, R9 <- aCount
  movss xmm0, xmm1
  shufps xmm1, xmm0, 0  //xmm1 <- 4 x B
  mov rax, rcx // RAX <- pA
  mov rdx, r8  // RDX <- pRes
  mov rcx, r9
  shr rcx, 2
  jz @rest
@mainLoop:
  movups xmm0, [rax]
  subps xmm0, xmm1
  movups [rdx], xmm0
  add rax, 16
  add rdx, 16
  dec rcx
  jnz @mainLoop

@rest:
  mov rcx, r9
  and rcx, 3
  jz @end
@restLoop:
  movd xmm0, [rax]
  subss xmm0, xmm1
  movd [rdx], xmm0
  add rax, 4
  add rdx, 4
  dec rcx
  jnz @restLoop
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * SizeOf(Single);
  while PByte(pA) < pEnd do begin
    pRes^ := pA^ - B;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecSub(A: Single; pB: PSingle; pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx64)}
asm
  //XMM0 <- A, RDX <- pB, R8 <- pRes, R9 <- aCount
  movss xmm1, xmm0
  shufps xmm1, xmm0, 0  //xmm1 <- 4 x B
  movaps xmm2, xmm1
  mov rax, rdx // RAX <- pB
  mov rdx, r8  // RDX <- pRes
  mov rcx, r9
  shr rcx, 2
  jz @rest
@mainLoop:
  movaps xmm0, xmm2
  movups xmm1, [rax]
  subps xmm0, xmm1
  movups [rdx], xmm0
  add rax, 16
  add rdx, 16
  dec rcx
  jnz @mainLoop

@rest:
  mov rcx, r9
  and rcx, 3
  jz @end
@restLoop:
  movss xmm0, xmm2
  movd xmm1, [rax]
  subss xmm0, xmm1
  movd [rdx], xmm0
  add rax, 4
  add rdx, 4
  dec rcx
  jnz @restLoop
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pB) + aCount * SizeOf(Single);
  while PByte(pB) < pEnd do begin
    pRes^ := A - pB^;
    Inc(pRes);
    Inc(pB);
  end;
end;
{$endif}

procedure VecSub(pA: PCmplx128; const B: Double; pRes: PCmplx128; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  test ecx, ecx
  jz @end
  movsd xmm1, [ebp + 8]
@L:
  movupd xmm0, [eax]
  subsd xmm0, xmm1
  movupd [edx], xmm0
  add eax, 16
  add edx, 16
  dec ecx
  jnz @L
@end:
end;
{$elseif defined(ASMx64)}
asm
  test r9, r9
  jz @end
@L:
  movupd xmm0, [rcx]
  subsd xmm0, xmm1
  movupd [r8], xmm0
  add rcx, 16
  add r8, 16
  dec r9
  jnz @L
@end:
end;
{$else}
var pEnd: PByte;
    value: TCmplx128;
begin
  pEnd := PByte(pA) + aCount * SizeOf(TCmplx128);
  while PByte(pA) < pEnd do begin
    value := pA^;
    with value do
      Re := Re - B;
    pRes^ := value;
    Inc(pA);
    Inc(pRes);
  end;
end;
{$endif}

procedure VecSub(const A: Double; pB, pRes: PCmplx128; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  test ecx, ecx
  jz @end
  movsd xmm2, [ebp + 8]
{$ifdef FPC}
  movq xmm3, [rip + cSgnMaskF64]
{$else}
  movq xmm3, cSgnMaskF64
{$endif}
  pslldq xmm3, 8
@L:
  movupd xmm0, [eax]
  movapd xmm1, xmm2
  subsd xmm1, xmm0
  movsd xmm0, xmm1
  xorpd xmm0, xmm3
  movupd [edx], xmm0
  add eax, 16
  add edx, 16
  dec ecx
  jnz @L
@end:
end;
{$elseif defined(ASMx64)}
asm
  test r9, r9
  jz @end
  movapd xmm2, xmm0
{$ifdef FPC}
  movq xmm3, [rip + cSgnMaskF64]
{$else}
  movq xmm3, cSgnMaskF64
{$endif}
  pslldq xmm3, 8
@L:
  movupd xmm0, [rdx]
  movapd xmm1, xmm2
  subsd xmm1, xmm0
  movsd xmm0, xmm1
  xorpd xmm0, xmm3
  movupd [r8], xmm0
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L
@end:
end;
{$else}
var pEnd: PByte;
    value: TCmplx128;
begin
  pEnd := PByte(pB) + aCount * cC128Sz;
  while PByte(pB) < pEnd do begin
    value := pB^;
    with value do begin
      Re := A - Re;
      Im := -Im;
    end;
    pRes^ := value;
    Inc(pB);
    Inc(pRes);
  end;
end;
{$endif}

procedure VecSubInPlace(pA, pB: PDouble; aAStep, aBStep, aCount: NativeInt);
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * aAStep * cF64Sz;
  while PByte(pA) <> pEnd do begin
    pA^ := pA^ - pB^;
    Inc(pA, aAStep);
    Inc(pB, aBStep);
  end;
end;

procedure VecSubInPlace(pA, pB: PSingle; aAStep, aBStep, aCount: NativeInt);
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * aAStep * cF32Sz;
  while PByte(pA) <> pEnd do begin
    pA^ := pA^ - pB^;
    Inc(pA, aAStep);
    Inc(pB, aBStep);
  end;
end;

procedure VecNeg(pA, pRes: PDouble; aCount: NativeInt);
{$if defined(ASMx86)}
// EAX <- pA, EDX <- pRes, ECX <- aCount
asm
{$ifdef DEBUG}
  test ecx, ecx
  jns @begin
  call RaiseNegativeLength
@begin:
{$endif}
  push esi
  mov esi, eax
{$ifdef FPC}
  movddup xmm1, [rip + cSgnMaskF64]
{$else}
  movddup xmm1, cSgnMaskF64
{$endif}
  mov eax, ecx
  shr eax, 2
  jz @rest
@L:
  movupd xmm0, [esi]
  xorpd xmm0, xmm1
  movupd [edx], xmm0
  add esi, 16
  add edx, 16
  movupd xmm0, [esi]
  xorpd xmm0, xmm1
  movupd [edx], xmm0
  add esi, 16
  add edx, 16
  dec eax
  jnz @L
@rest:
  and ecx, 7
  jz @end
@Lrest:
  movq xmm0, [esi]
  xorpd xmm0, xmm1
  movq [edx], xmm0
  add esi, 8
  add edx, 8
  dec ecx
  jnz @Lrest
@end:
  pop esi
end;
{$elseif defined(ASMx64)}
// RCX <- pA, RDX <- pRes, R8 <- aCount
asm
{$ifdef DEBUG}
  test r8, r8
  jns @begin
  sub rsp, 40
  call RaiseNegativeLength
@begin:
{$endif}
{$ifdef FPC}
  movddup xmm1, [rip + cSgnMaskF64]
{$else}
  movddup xmm1, cSgnMaskF64
{$endif}
  mov rax, r8
  shr rax, 2
  jz @rest
@L:
  movupd xmm0, [rcx]
  xorpd xmm0, xmm1
  movupd [rdx], xmm0
  add rcx, 16
  add rdx, 16
  movupd xmm0, [rcx]
  xorpd xmm0, xmm1
  movupd [rdx], xmm0
  add rcx, 16
  add rdx, 16
  dec rax
  jnz @L
@rest:
  and r8, 7
  jz @end
@Lrest:
  movq xmm0, [rcx]
  xorpd xmm0, xmm1
  movq [rdx], xmm0
  add rcx, 8
  add rdx, 8
  dec r8
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF64Sz;
  while PByte(pA) < pEnd do begin
    pRes^  := -pA^;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecNeg(pA, pRes: PSingle; aCount: NativeInt);
const cSgnMask: UInt64 = $8000000080000000;
{$if defined(ASMx86)}
// EAX <- pA, EDX <- pRes, ECX <- aCount
asm
{$ifdef DEBUG}
  test ecx, ecx
  jns @begin
  call RaiseNegativeLength
@begin:
{$endif}
{$ifdef FPC}
  movddup xmm1, [rip + cSgnMask]
{$else}
  movddup xmm1, cSgnMask
{$endif}
  push ebx
  mov ebx, ecx
  shr ecx, 3
  jz @rest
@L:
  movups xmm0, [eax]
  xorps xmm0, xmm1
  movups [edx], xmm0
  add eax, 16
  add edx, 16
  movups xmm0, [eax]
  xorps xmm0, xmm1
  movups [edx], xmm0
  add eax, 16
  add edx, 16
  dec ecx
  jnz @L
@rest:
  and ebx, 7
  jz @end
@Lrest:
  movd xmm0, [eax]
  xorps xmm0, xmm1
  movd [edx], xmm0
  add eax, 4
  add edx, 4
  dec ebx
  jnz @Lrest
@end:
  pop ebx
end;
{$elseif defined(ASMx64)}
// RCX <- pA, RDX <- pRes, R8 <- aCount
asm
{$ifdef DEBUG}
  test r8, r8
  jns @begin
  call RaiseNegativeLength
@begin:
{$endif}
{$ifdef FPC}
  movddup xmm1, [rip + cSgnMask]
{$else}
  movddup xmm1, cSgnMask
{$endif}
  mov rax, r8
  shr rax, 3
  jz @rest
@L:
  movups xmm0, [rcx]
  xorps xmm0, xmm1
  movups [rdx], xmm0
  add rcx, 16
  add rdx, 16
  movups xmm0, [rcx]
  xorps xmm0, xmm1
  movups [rdx], xmm0
  add rcx, 16
  add rdx, 16
  dec rax
  jnz @L
@rest:
  and r8, 7
  jz @end
@Lrest:
  movd xmm0, [rcx]
  xorps xmm0, xmm1
  movd [rdx], xmm0
  add rcx, 4
  add rdx, 4
  dec r8
  jnz @Lrest
@end:
end;
{$else}
var pEnd, pEndu: PByte;
begin
  pEnd := PByte(pA) + aCount * cF32Sz;
  pEndu := PByte(pA) + (aCount and (not NativeInt(3))) * cF32Sz;
  while PByte(pA) < pEndu do begin
    PUInt64(pRes)^ := PUInt64(pA)^ xor cSgnMask;
    Inc(pRes, 2);
    Inc(pA, 2);
    PUInt64(pRes)^ := PUInt64(pA)^ xor cSgnMask;
    Inc(pRes, 2);
    Inc(pA, 2);
  end;
  while PByte(pA) < pEnd do begin
    pRes^ := -pA^;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecAbs(pA, pRes: PDouble; aCount: NativeInt);
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF64Sz;
  while PByte(pA) < pEnd do begin
    pRes^ := Abs(pA^);
    Inc(pRes);
    Inc(pA);
  end;
end;

procedure VecAbs(pA, pRes: PSingle; aCount: NativeInt);
const cMask = $7FFFFFFF7FFFFFFF;
var pEnd, pEndu: PByte;
begin
  pEnd := PByte(pA) + aCount * cF32Sz;
  pEndu := PByte(pA) + (aCount and (not NativeInt(3))) * cF32Sz;
  while PByte(pA) < pEndu do begin
    PUInt64(pRes)^ := PUInt64(pA)^ and cMask;
    Inc(pRes, 2);
    Inc(pA, 2);
    PUInt64(pRes)^ := PUInt64(pA)^ and cMask;
    Inc(pRes, 2);
    Inc(pA, 2);
  end;
  while PByte(pA) < pEnd do begin
    pRes^ := Abs(pA^);
    Inc(pRes);
    Inc(pA);
  end;
end;

procedure VecAbs(pA: PCmplx128; pRes: PDouble; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pRes, R8 <- aCount
asm
  mov r9, r8
  shr r8, 1
  jz @rest
@L:
  movupd xmm0, [rcx]
  movupd xmm2, [rcx + 16]
  mulpd xmm0, xmm0
  mulpd xmm2, xmm2
  movhlps xmm1, xmm0
  movhlps xmm3, xmm2
  addsd xmm0, xmm1
  addsd xmm2, xmm3
  movlhps xmm0, xmm2
  sqrtpd xmm0, xmm0
  movupd [rdx], xmm0
  add rcx, 32
  add rdx, 16
  dec r8
  jnz @L
@rest:
  and r9, 1
  jz @end
  movupd xmm0, [rcx]
  mulpd xmm0, xmm0
  movhlps xmm1, xmm0
  addsd xmm0, xmm1
  sqrtsd xmm0, xmm0
  movsd [rdx], xmm0
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cC128Sz;
  while PByte(pA) < pEnd do begin
    with pA^ do
      pRes^ := Sqrt(Sqr(Re) + Sqr(Im));
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecMul(pA, pB, pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  //EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 2
  jz @rest
@mainLoop:
  movups xmm0, [eax]
  movups xmm1, [edx]
  mulps xmm0, xmm1
  movups [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @mainLoop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 3
  jz @end
@restLoop:
  movd xmm0, [eax]
  movd xmm1, [edx]
  mulss xmm0, xmm1
  movd [edi], xmm0
  add eax, 4
  add edx, 4
  add edi, 4
  dec ecx
  jnz @restLoop
@end:
  pop edi
end;
{$elseif defined(ASMx64)}
asm
  //RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
  mov rax, rcx
  mov rcx, r9
  shr rcx, 2
  jz @rest
@mainLoop:
  movups xmm0, [rax]
  movups xmm1, [rdx]
  mulps xmm0, xmm1
  movups [r8], xmm0
  add rax, 16
  add rdx, 16
  add r8, 16
  dec rcx
  jnz @mainLoop

@rest:
  mov rcx, r9
  and rcx, 3
  jz @end
@restLoop:
  movd xmm0, [rax]
  movd xmm1, [rdx]
  mulss xmm0, xmm1
  movd [r8], xmm0
  add rax, 4
  add rdx, 4
  add r8, 4
  dec rcx
  jnz @restLoop
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF32Sz;
  while PByte(pA) < pEnd do begin
    pRes^  := pA^ * pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMul(pA, pB, pRes: PDouble; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  //EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 1
  jz @rest
@Loop:
  movupd xmm0, [eax]
  movupd xmm1, [edx]
  mulpd xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @Loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 1
  jz @end
  movq xmm0, [eax]
  movq xmm1, [edx]
  mulsd xmm0, xmm1
  movq [edi], xmm0
@end:
  pop edi
end;
{$elseif defined(ASMx64)}
asm
  //RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
  mov r10, r9
  shr r9, 2
  jz @rest
@L:
{$ifdef AVX}
  vmovupd ymm0, [rcx]
  vmovupd ymm1, [rdx]
  vmulpd ymm0, ymm0, ymm1
  vmovupd [r8], ymm0
{$else}
  movupd xmm0, [rcx]
  movupd xmm1, [rdx]
  movupd xmm2, [rcx + 16]
  movupd xmm3, [rdx + 16]
  mulpd xmm0, xmm1
  mulpd xmm2, xmm3
  movupd [r8], xmm0
  movupd [r8 + 16], xmm2
{$endif}
  add rcx, 32
  add rdx, 32
  add r8, 32
  dec r9
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r10, 3
  jz @end
@Lrest:
  movq xmm0, [rcx]
  movq xmm1, [rdx]
  mulsd xmm0, xmm1
  movq [r8], xmm0
  add rcx, 8
  add rdx, 8
  add r8, 8
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF64Sz;
  while PByte(pA) < pEnd do begin
    pRes^  := pA^ * pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMul(pA, pB, pRes: PCmplx64; aCount: NativeInt);
{$if defined(ASMx64)}
 // RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 1
  jz @rest
@L:
  movups xmm0, [rcx]      // xmm0 <- (a[k], a[k+1])
  movups xmm1, [rdx]      // xmm1 <- (b[k], b[k+1])
  pshufd xmm2, xmm0, $14  // xmm2 <- (a[k].re, a[k].im, a[k].im, a[k].re)
  pshufd xmm3, xmm1, $50  // xmm3 <- (b[k].re, b[k].re, b[k].im, b[k].im)
  mulps xmm2, xmm3
  movhlps xmm3, xmm2
  addsubps xmm2, xmm3
  movq [r8], xmm2         // res[k] <- a[k] * b[k]
  pshufd xmm0, xmm0, $be  // xmm0 <- (a[k+1].re, a[k+1].im, a[k+1].im, a[k+1].re)
  pshufd xmm1, xmm1, $fa  // xmm1 <- (b[k+1].re, b[k+1].re, b[k+1].im, b[k+1].im)
  mulps xmm0, xmm1
  movhlps xmm1, xmm0
  addsubps xmm0, xmm1
  movq [r8 + 8], xmm0     // res[k+1] <- a[k+1] * b[k+1]
  add rcx, 16
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L
@rest:
  and r10, 1
  jz @end
  movq xmm0, [rcx]
  movq xmm1, [rdx]
  pshufd xmm2, xmm0, $14  // xmm2 <- (a.re, a.im, a.im, a.re)
  pshufd xmm3, xmm1, $50  // xmm3 <- (b.re, b.re, b.im, b.im)
  mulps xmm2, xmm3
  movhlps xmm3, xmm2
  addsubps xmm2, xmm3
  movq [r8], xmm2
@end:
end;
{$else}
var pEnd: PByte;
    tmp: TCmplx64;
begin
  pEnd := PByte(pA) + aCount * SizeOf(TCmplx64);
  while PByte(pA) < pEnd do begin
    with tmp do begin
      Re := pA^.Re * pB^.Re - pA^.Im * pB^.Im;
      Im := pA^.Im * pB^.Re + pA^.Re * pB^.Im;
      pRes^.Re := Re;
      pRes^.Im := Im;
    end;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMul(pA, pB, pRes: PCmplx128; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  //EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  test ecx, ecx
  jz @end
@L:
  movddup xmm2, [eax] // xmm2 <- (ar, ar)
  movddup xmm3, [eax + 8] // xmm3 <- (ai, ai)
  movupd xmm1, [edx]  // xmm1 <- (br, bi)
  mulpd xmm2, xmm1   // xmm2 <- (br*ar, bi*ar)
  mulpd xmm3, xmm1   // xmm3 <- (br*ai, bi*ai)
  pshufd xmm3, xmm3, $4e // xmm3 <- (bi*ai, br*ai)
  addsubpd xmm2, xmm3 // xmm2 <- a * b
  movupd [edi], xmm2
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @L
@end:
  pop edi
end;
{$elseif defined(ASMx64)}
asm
  //RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
  test r9, r9
  jz @end
  mov r10, r9
  shr r9, 1
  jz @rest
@L:
{$ifdef AVX}
  vmovupd ymm0, [rcx]      // a = ar0,ai0, ar1,ai1
  vmovupd ymm1, [rdx]      // b = br0,bi0, br1,bi1
  // duplicate real parts of A
  vpermilpd ymm2, ymm0, 0  // ar0,ar0, ar1,ar1
  // duplicate imag parts of A
  vpermilpd ymm3, ymm0, 15 // ai0,ai0, ai1,ai1
  // real contribution
  vmulpd ymm2, ymm2, ymm1  // ar*br , ar*bi
  // swap real/imag in B
  vpermilpd ymm4, ymm1, 5  // bi0,br0, bi1,br1
  // imag contribution
  vmulpd ymm3, ymm3, ymm4  // ai*bi , ai*br
  // combine
  vaddsubpd ymm0, ymm2, ymm3
  vmovupd [r8], ymm0
  add rcx, 32
  add rdx, 32
  add r8, 32
{$else}
  movddup xmm2, [rcx] // xmm2 <- (ar, ar)
  movddup xmm3, [rcx + 8] // xmm3 <- (ai, ai)
  movupd xmm1, [rdx]  // xmm1 <- (br, bi)
  mulpd xmm2, xmm1   // xmm2 <- (br*ar, bi*ar)
  mulpd xmm3, xmm1   // xmm3 <- (br*ai, bi*ai)
  pshufd xmm3, xmm3, $4e // xmm3 <- (bi*ai, br*ai)
  addsubpd xmm2, xmm3 // xmm2 <- a * b
  movupd [r8], xmm2
  add rcx, 16
  add rdx, 16
  add r8, 16

  movddup xmm2, [rcx] // xmm2 <- (ar, ar)
  movddup xmm3, [rcx + 8] // xmm3 <- (ai, ai)
  movupd xmm1, [rdx]  // xmm1 <- (br, bi)
  mulpd xmm2, xmm1   // xmm2 <- (br*ar, bi*ar)
  mulpd xmm3, xmm1   // xmm3 <- (br*ai, bi*ai)
  pshufd xmm3, xmm3, $4e // xmm3 <- (bi*ai, br*ai)
  addsubpd xmm2, xmm3 // xmm2 <- a * b
  movupd [r8], xmm2
  add rcx, 16
  add rdx, 16
  add r8, 16
{$endif}
  dec r9
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r10, 1
  jz @end
  movddup xmm2, [rcx] // xmm2 <- (ar, ar)
  movddup xmm3, [rcx + 8] // xmm3 <- (ai, ai)
  movupd xmm1, [rdx]  // xmm1 <- (br, bi)
  mulpd xmm2, xmm1   // xmm2 <- (br*ar, bi*ar)
  mulpd xmm3, xmm1   // xmm3 <- (br*ai, bi*ai)
  pshufd xmm3, xmm3, $4e // xmm3 <- (bi*ai, br*ai)
  addsubpd xmm2, xmm3 // xmm2 <- a * b
  movupd [r8], xmm2
@end:
end;
{$else}
var pEnd: PByte;
    tmp: TCmplx128;
begin
  pEnd := PByte(pA) + aCount * cC128Sz;
  while PByte(pA) < pEnd do begin
    with tmp do begin
      Re := pA^.Re * pB^.Re - pA^.Im * pB^.Im;
      Im := pA^.Im * pB^.Re + pA^.Re * pB^.Im;
      pRes^.Re := Re;
      pRes^.Im := Im;
    end;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMul(pA: PSingle; B: Single; pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  //EAX <- pA, EDX <- pRes, ECX <- aCount, [EBP + 8] <- B
  movd xmm1, [ebp + 8]
  movss xmm0, xmm1
  shufps xmm1, xmm0, 0  //xmm1 <- 4 x B
  mov [ebp + 8], ecx
  shr ecx, 2
  jz @rest
@L:
  movups xmm0, [eax]
  mulps xmm0, xmm1
  movups [edx], xmm0
  add eax, 16
  add edx, 16
  dec ecx
  jnz @L

@rest:
  mov ecx, [ebp + 8]
  and ecx, 3
  jz @end
@Lrest:
  movd xmm0, [eax]
  mulss xmm0, xmm1
  movd [edx], xmm0
  add eax, 4
  add edx, 4
  dec ecx
  jnz @Lrest
@end:
end;
{$elseif defined(ASMx64)}
asm
  //RCX <- pA, XMM1 <- B, R8 <- pRes, R9 <- aCount
  mov rax, rcx // RAX <- pA
  mov rdx, r8  // RDX <- pRes
  movss xmm0, xmm1
  shufps xmm1, xmm0, 0  //xmm1 <- 4 x B
  mov rcx, r9
  shr rcx, 2
  jz @rest
@L:
  movups xmm0, [rax]
  mulps xmm0, xmm1
  movups [rdx], xmm0
  add rax, 16
  add rdx, 16
  dec rcx
  jnz @L

@rest:
  mov rcx, r9
  and rcx, 3
  jz @end
@Lrest:
  movd xmm0, [rax]
  mulss xmm0, xmm1
  movd [rdx], xmm0
  add rax, 4
  add rdx, 4
  dec rcx
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF32Sz;
  while PByte(pA) < pEnd do begin
    pRes^  := pA^ * B;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecMul(pA: PDouble; const B: Double; pRes: PDouble; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  //EAX <- pA, EDX <- pRes, ECX <- aCount, [EBP + 8] <- B
  movddup xmm1, [ebp + 8]
  mov [ebp + 8], ecx
  shr ecx, 1
  jz @rest
@Loop:
  movupd xmm0, [eax]
  mulpd xmm0, xmm1
  movupd [edx], xmm0
  add eax, 16
  add edx, 16
  dec ecx
  jnz @Loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 1
  jz @end
  movq xmm0, [eax]
  mulsd xmm0, xmm1
  movq [edx], xmm0
@end:
end;
{$elseif defined(ASMx64)}
asm
  movddup xmm1, xmm1
  mov r10, r9
  shr r9, 1
  jz @rest
@L:
  movupd xmm0, [rcx]
  mulpd xmm0, xmm1
  movupd [r8], xmm0
  add rcx, 16
  add r8, 16
  dec r9
  jnz @L
@rest:
  and r10, 1
  jz @end
  movsd xmm0, [rcx]
  mulsd xmm0, xmm1
  movsd [r8], xmm0
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF64Sz;
  while PByte(pA) < pEnd do begin
    pRes^  := pA^ * B;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecMul(pA: PCmplx64; const B: TCmplx64; pRes: PCmplx64; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- @B, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  movq xmm5, [rdx]        // xmm5 <- b
  pshufd xmm5, xmm5, $50  // xmm5 <- (br, br, bi, bi)
  shr r9, 1
  jz @rest
@L:
  movups xmm0, [rcx]      // xmm0 <- (a[k], a[k+1])
  pshufd xmm1, xmm0, $14  // xmm1 <- (a[k].re, a[k].im, a[k].im, a[k].re)
  mulps xmm1, xmm5
  movhlps xmm2, xmm1
  addsubps xmm1, xmm2     // xmm1 <- a[k]*b[k]
  pshufd xmm3, xmm0, $be  // xmm2 <- (a[k+1].re, a[k+1].im, a[k+1].im, a[k+1].re)
  mulps xmm3, xmm5
  movhlps xmm4, xmm3
  addsubps xmm3, xmm4     // xmm3 <- a[k+1]*b[k+1]
  movq [r8], xmm1         // res[k] <- a[k]*b[k]
  movq [r8 + 8], xmm3     // res[k+1] <- a[k+1]*b[k+1]
  add rcx, 16
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L

@rest:
  and r10, 1
  jz @end
  movq xmm0, [rcx]
  pshufd xmm1, xmm0, $14
  mulps xmm1, xmm5
  movhlps xmm2, xmm1
  addsubps  xmm1, xmm2
  movq [r8], xmm1
@end:
end;
{$else}
var pEnd: PByte;
    tmpRe: Single;
begin
  pEnd := PByte(pA) + aCount * SizeOf(TCmplx64);
  while PByte(pA) < pEnd do begin
    with pRes^ do begin
      tmpRe := pA^.Re;
      Re := tmpRe * B.Re - pA^.Im * B.Im;
      Im := tmpRe * B.Im + pA^.Im * B.Re;
    end;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecMul(pA: PCmplx128; const B: TCmplx128; pRes: PCmplx128; aCount: NativeInt);
{$if defined(ASMx86)}
// EAX <- pA, EDX <- @B, ECX <- pRes, [EBP + 8] <- aCount
asm
  movupd xmm2, [edx]        // xmm2 <- (br, bi)
  mov edx, ecx              // edx <- pRes
  mov ecx, [ebp + 8]        // ecx <- aCount
  test ecx, ecx
  jz @end
  pshufd xmm3, xmm2, $4e    // xmm3 <- (bi, br)
@L:
  movddup xmm0, [eax]       // xmm0 <- (ar, ar)
  movddup xmm1, [eax + 8]   // xmm1 <- (ai, ai)
  mulpd xmm0, xmm2          // xmm0 <- (ar*br, ar*bi)
  mulpd xmm1, xmm3          // xmm1 <- (ai*bi, ai*br)
  addsubpd xmm0, xmm1       // xmm0 <- (ai*br-ar*bi, ar*br+ai*bi)
  movupd [edx], xmm0
  add eax, 16
  add edx, 16
  dec ecx
  jnz @L
@end:
end;
{$elseif defined(ASMx64)}
// RCX <- pA, RDX <- @B, R8 <- pRes, R9 <- aCount
asm
  test r9, r9
  jz @end
  movupd xmm2, [rdx]        // xmm2 <- (br, bi)
  pshufd xmm3, xmm2, $4e    // xmm3 <- (bi, br)
@L:
  movddup xmm0, [rcx]       // xmm0 <- (ar, ar)
  movddup xmm1, [rcx + 8]   // xmm1 <- (ai, ai)
  mulpd xmm0, xmm2          // xmm0 <- (ar*br, ar*bi)
  mulpd xmm1, xmm3          // xmm1 <- (ai*bi, ai*br)
  addsubpd xmm0, xmm1       // xmm0 <- (ai*br-ar*bi, ar*br+ai*bi)
  movupd [r8], xmm0
  add rcx, 16
  add r8, 16
  dec r9
  jnz @L
@end:
end;
{$else}
var pEnd: PByte;
    s: TCmplx128;
    tmpRe: Double;
begin
  s := B;
  pEnd := PByte(pA) + aCount * cC128Sz;
  while PByte(pA) < pEnd do begin
    tmpRe := pA^.Re * s.Re - pA^.Im * s.Im;
    pRes^.Im := pA^.Re * s.Im + pA^.Im * s.Re;
    pRes^.Re := tmpRe;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecDiv(pA, pB, pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 3
  jz @rest
@L:
  movups xmm0, [rcx]
  movups xmm1, [rdx]
  divps xmm0, xmm1
  movups  [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16

  movups xmm0, [rcx]
  movups xmm1, [rdx]
  divps xmm0, xmm1
  movups  [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16

  dec r9
  jnz @L
@rest:
  and r10, 7
  jz @end
@Lrest:
  movss xmm0, [rcx]
  movss xmm1, [rdx]
  divss xmm0, xmm1
  movss [r8], xmm0
  add rcx, 4
  add rdx, 4
  add r8, 4
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF32Sz;
  while PByte(pA) < pEnd do begin
    pRes^ := pA^ / pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecDiv(pA, pB, pRes: PCmplx128; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  //EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  test ecx, ecx
  jz @end
@loop:
  movddup xmm2, [eax]       // xmm2 <- (ar, ar)
  movddup xmm3, [eax + 8]   // xmm3 <- (ai, ai)
  movupd xmm1, [edx]        // xmm1 <- (br, bi)
  mulpd xmm3, xmm1          // xmm3 <- (ai*br, ai*bi)
  pshufd xmm1, xmm1, $4e    // xmm1 <- (bi, br)
  mulpd xmm2, xmm1          // xmm2 <- (ar*bi, ar*br)
  addsubpd xmm3, xmm2       // xmm3 <- (ai*br-ar*bi, ar*br+ai*bi)
  pshufd xmm3, xmm3, $4e    // xmm3 <- (ar*br+ai*bi, ai*br-ar*bi)

  mulpd xmm1, xmm1
  movhlps xmm2, xmm1
  addsd xmm1, xmm2
  movlhps xmm1, xmm1
  divpd xmm3, xmm1          // xmm3 <- xmm3 / b^2
  movupd [edi], xmm3

  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @loop
@end:
  pop edi
end;
{$elseif defined(ASMx64)}
asm
  test r9, r9
  jz @end
@loop:
  movddup xmm2, [rcx]       // xmm2 <- (ar, ar)
  movddup xmm3, [rcx + 8]   // xmm3 <- (ai, ai)
  movupd xmm1, [rdx]        // xmm1 <- (br, bi)
  mulpd xmm3, xmm1          // xmm3 <- (ai*br, ai*bi)
  pshufd xmm1, xmm1, $4e    // xmm1 <- (bi, br)
  mulpd xmm2, xmm1          // xmm2 <- (ar*bi, ar*br)
  addsubpd xmm3, xmm2       // xmm3 <- (ai*br-ar*bi, ar*br+ai*bi)
  pshufd xmm3, xmm3, $4e    // xmm3 <- (ar*br+ai*bi, ai*br-ar*bi)

  mulpd xmm1, xmm1
  movhlps xmm2, xmm1
  addsd xmm1, xmm2
  movlhps xmm1, xmm1
  divpd xmm3, xmm1          // xmm3 <- xmm3 / b^2
  movupd [r8], xmm3

  add rcx, 16
  add rdx, 16
  add r8, 16
  dec r9
  jnz @loop
@end:
end;
{$else}
var pEnd: PByte;
    denom, tmpRe: Double;
begin
  pEnd := PByte(pA) + aCount * cC128Sz;
  while PByte(pA) < pEnd do begin
    with pB^ do begin
      denom := Re * Re + Im * Im;
      tmpRe := (pA^.Re * Re + pA^.Im * Im) / denom;
      pRes^.Im := (pA^.Im * Re - pA^.Re * Im) / denom;
      pRes^.Re := tmpRe;
    end;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecDiv(const A: TCmplx128; pB, pRes: PCmplx128; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  movddup xmm4, [eax]
  movddup xmm5, [eax + 8]
  mov eax, ecx
  mov ecx, [ebp + 8]
  test ecx, ecx
  jz @end
@L:
  movapd xmm2, xmm4
  movapd xmm3, xmm5
  movupd xmm1, [edx]
  mulpd xmm3, xmm1
  pshufd xmm1, xmm1, $4e
  mulpd xmm2, xmm1
  addsubpd xmm3, xmm2
  pshufd xmm3, xmm3, $4e
  mulpd xmm1, xmm1
  movhlps xmm2, xmm1
  addsd xmm1, xmm2
  movlhps xmm1, xmm1
  divpd xmm3, xmm1
  movupd [eax], xmm3
  add edx, 16
  add eax, 16
  dec ecx
  jnz @L
@end:
end;
{$elseif defined(ASMx64)}
asm
  test r9, r9
  jz @end
  movddup xmm4, [rcx]
  movddup xmm5, [rcx + 8]
@L:
  movapd xmm2, xmm4
  movapd xmm3, xmm5
  movupd xmm1, [rdx]
  mulpd xmm3, xmm1
  pshufd xmm1, xmm1, $4e
  mulpd xmm2, xmm1
  addsubpd xmm3, xmm2
  pshufd xmm3, xmm3, $4e
  mulpd xmm1, xmm1
  movhlps xmm2, xmm1
  addsd xmm1, xmm2
  movlhps xmm1, xmm1
  divpd xmm3, xmm1
  movupd [r8], xmm3
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L
@end:
end;
{$else}
var pEnd: PByte;
    s: TCmplx128;
    denom, tmpRe: Double;
begin
  s := A;
  pEnd := PByte(pB) + aCount * cC128Sz;
  while PByte(pB) < pEnd do begin
    with pB^ do begin
      denom := Re * Re + Im * Im;
      tmpRe := (s.Re * Re + s.Im * Im) / denom;
      pRes^.Im := (s.Im * Re - s.Re * Im) / denom;
      pRes^.Re := tmpRe;
    end;
    Inc(pB);
    Inc(pRes);
  end;
end;
{$endif}

procedure VecAddWithSat(pA, pB, pRes: PUInt8; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 4
  jz @rest
@loop:
  movupd xmm0, [eax]
  movupd xmm1, [edx]
  paddusb xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 15
  jz @end
  push ebx
  push esi
  mov esi, eax
@restloop:
  mov bl, 0
  mov al, [esi]
  add al, [edx]
  adc bl, 0
  jnz @sat
  mov [edi], al
  jmp @testEnd
@sat:
  mov byte ptr [edi], $FF
@testEnd:
  inc esi
  inc edx
  inc edi
  dec ecx
  jnz @restLoop

  pop esi
  pop ebx
@end:
  pop edi
end;
{$else}
var pEnd: PByte;
    v: UInt16;
begin
  pEnd := PByte(pA) + aCount;
  while PByte(pA) < pEnd do begin
    v := pA^ + pB^;
    if v <= MAX_UINT8 then
      pRes^ := v
    else
      pRes^ := MAX_UINT8;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecAddWithSat(pA, pB, pRes: PUInt16; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 3
  jz @rest
@loop:
  movupd xmm0, [eax]
  movupd xmm1, [edx]
  paddusw xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 7
  jz @end
  push ebx
  push esi
  mov esi, eax
@restloop:
  mov bx, 0
  mov ax, [esi]
  add ax, [edx]
  adc bx, 0
  jnz @sat
  mov [edi], ax
  jmp @testEnd
@sat:
  mov word ptr [edi], $FFFF
@testEnd:
  add esi, 2
  add edx, 2
  add edi, 2
  dec ecx
  jnz @restLoop

  pop esi
  pop ebx
@end:
  pop edi
end;
{$else}
var pEnd: PByte;
    v: UInt32;
begin
  pEnd := PByte(pA) + aCount * SizeOf(UInt16);
  while PByte(pA) < pEnd do begin
    v := pA^ + pB^;
    if v <= MAX_UINT16 then
      pRes^ := v
    else
      pRes^ := MAX_UINT16;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecAddWithSat(pA: PUInt8; B: UInt8; pRes: PUInt8; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pA, EDX <- B, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 4
  jz @rest
  push eax
  mov eax, edx
  call _dup_I8_xmm1
  pop eax
@loop:
  movupd xmm0, [eax]
  paddusb xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edi, 16
  dec ecx
  jnz @loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 15
  jz @end
  push ebx
  push esi
  mov esi, eax
@restloop:
  mov bl, 0
  mov al, [esi]
  add al, dl
  adc bl, 0
  jnz @sat
  mov [edi], al
  jmp @testEnd
@sat:
  mov byte ptr [edi], $FF
@testEnd:
  inc esi
  inc edi
  dec ecx
  jnz @restLoop

  pop esi
  pop ebx
@end:
  pop edi
end;
{$else}
var pEnd: PByte;
    v: UInt16;
begin
  pEnd := PByte(pA) + aCount;
  while PByte(pA) < pEnd do begin
    v := pA^ + B;
    if v <= MAX_UINT8 then
      pRes^ := v
    else
      pRes^ := MAX_UINT8;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecAddWithSat(pA: PUInt16; B: UInt16; pRes: PUInt16; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pA, EDX <- B, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 3
  jz @rest
  push eax
  mov eax, edx
  call _dup_I16_xmm1
  pop eax
@loop:
  movupd xmm0, [eax]
  paddusw xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edi, 16
  dec ecx
  jnz @loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 7
  jz @end
  push ebx
  push esi
  mov esi, eax
@restloop:
  mov bx, 0
  mov ax, [esi]
  add ax, dx
  adc bx, 0
  jnz @sat
  mov [edi], ax
  jmp @testEnd
@sat:
  mov word ptr [edi], $FFFF
@testEnd:
  add esi, 2
  add edi, 2
  dec ecx
  jnz @restloop

  pop esi
  pop ebx
@end:
  pop edi
end;
{$else}
var pEnd: PByte;
    v: UInt32;
begin
  pEnd := PByte(pA) + aCount * SizeOf(UInt16);
  while PByte(pA) < pEnd do begin
    v := pA^ + B;
    if v <= MAX_UINT16 then
      pRes^ := v
    else
      pRes^ := MAX_UINT16;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecSubWithSat(pA, pB, pRes: PUInt8; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 4
  jz @rest
@L:
  movupd xmm0, [eax]
  movupd xmm1, [edx]
  psubusb xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @L

@rest:
  mov ecx, [ebp + 8]
  and ecx, 15
  jz @end
  push ebx
  push esi
  mov esi, eax
@Lrest:
  mov bl, 0
  mov al, [esi]
  sub al, [edx]
  adc bl, 0
  jnz @sat
  mov [edi], al
  jmp @testEnd
@sat:
  mov byte ptr [edi], 0
@testEnd:
  inc esi
  inc edx
  inc edi
  dec ecx
  jnz @Lrest

  pop esi
  pop ebx
@end:
  pop edi
end;
{$elseif defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 4
  jz @rest
@L:
  movupd xmm0, [rcx]
  movupd xmm1, [rdx]
  psubusb xmm0, xmm1
  movupd [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L

@rest:
  and r10, 15
  jz @end
@Lrest:
  mov r11b, 0
  mov al, [rcx]
  sub al, [rdx]
  adc r11b, 0
  jnz @sat
  mov [r8], al
  jmp @testEnd
@sat:
  mov byte ptr [r8], 0
@testEnd:
  inc rcx
  inc rdx
  inc r8
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    v: Int16;
begin
  pEnd := PByte(pA) + aCount;
  while PByte(pA) < pEnd do begin
    v := Int16(pA^) - pB^;
    if v >= 0 then
      pRes^ := v
    else
      pRes^ := 0;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecSubWithSat(pA, pB, pRes: PUInt16; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 3
  jz @rest
@loop:
  movupd xmm0, [eax]
  movupd xmm1, [edx]
  psubusw xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 7
  jz @end
  push ebx
  push esi
  mov esi, eax
@restloop:
  mov bx, 0
  mov ax, [esi]
  sub ax, [edx]
  adc bx, 0
  jnz @sat
  mov [edi], ax
  jmp @testEnd
@sat:
  mov word ptr [edi], 0
@testEnd:
  add esi, 2
  add edx, 2
  add edi, 2
  dec ecx
  jnz @restloop

  pop esi
  pop ebx
@end:
  pop edi
end;
{$else}
var pEnd: PByte;
    v: Int32;
begin
  pEnd := PByte(pA) + aCount * SizeOf(UInt16);
  while PByte(pA) < pEnd do begin
    v := Int32(pA^) - pB^;
    if v >= 0 then
      pRes^ := v
    else
      pRes^ := 0;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecSubWithSat(pA: PUInt8; B: UInt8; pRes: PUInt8; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pA, EDX <- B, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 4
  jz @rest
  push eax
  mov eax, edx
  call _dup_I8_xmm1
  pop eax
@loop:
  movupd xmm0, [eax]
  psubusb xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edi, 16
  dec ecx
  jnz @loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 15
  jz @end
  push ebx
  push esi
  mov esi, eax
@restloop:
  mov bl, 0
  mov al, [esi]
  sub al, dl
  adc bl, 0
  jnz @sat
  mov [edi], al
  jmp @testEnd
@sat:
  mov byte ptr [edi], 0
@testEnd:
  inc esi
  inc edi
  dec ecx
  jnz @restloop

  pop esi
  pop ebx
@end:
  pop edi
end;
{$else}
var pEnd: PByte;
    v: Int16;
begin
  pEnd := PByte(pA) + aCount;
  while PByte(pA) < pEnd do begin
    v := Int16(pA^) - B;
    if v >= 0 then
      pRes^ := v
    else
      pRes^ := 0;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecSubWithSat(pA: PUInt16; B: UInt16; pRes: PUInt16; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pA, EDX <- B, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 3
  jz @rest
  push eax
  mov eax, edx
  call _dup_I16_xmm1
  pop eax
@loop:
  movupd xmm0, [eax]
  psubusw xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edi, 16
  dec ecx
  jnz @loop

@rest:
  mov ecx, [ebp + 8]
  and ecx, 7
  jz @end
  push ebx
  push esi
  mov esi, eax
@restloop:
  mov bx, 0
  mov ax, [esi]
  sub ax, dx
  adc bx, 0
  jnz @sat
  mov [edi], ax
  jmp @testEnd
@sat:
  mov word ptr [edi], 0
@testEnd:
  add esi, 2
  add edi, 2
  dec ecx
  jnz @restloop

  pop esi
  pop ebx
@end:
  pop edi
end;
{$else}
var pEnd: PByte;
    v: Int32;
begin
  pEnd := PByte(pA) + aCount * SizeOf(UInt16);
  while PByte(pA) < pEnd do begin
    v := Int32(pA^) - B;
    if v >= 0 then
      pRes^ := v
    else
      pRes^ := 0;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecAnd(pA, pB, pRes: PByte; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pA, EDX <- pB, ECX <- pRes, [EBP + 8] <- aCount
  push edi
  mov edi, ecx
  mov ecx, [ebp + 8]
  shr ecx, 4
  jz @rest
@L:
  movupd xmm0, [eax]
  movupd xmm1, [edx]
  andpd xmm0, xmm1
  movupd [edi], xmm0
  add eax, 16
  add edx, 16
  add edi, 16
  dec ecx
  jnz @L

@rest:
  mov ecx, [ebp + 8]
  and ecx, 15
  jz @end
  push ebx
  push esi
  mov esi, eax
@Lrest:
  mov al, [esi]
  mov bl, [edx]
  and al, bl
  mov [edi], al
  inc esi
  inc edx
  inc edi
  dec ecx
  jnz @Lrest

  pop esi
  pop ebx
@end:
  pop edi
end;
{$elseif defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 4
  jz @rest15
@L:
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  pand xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L
@rest15:
  and r10, 15
  jz @end
  mov r9, r10
  shr r9, 3
  jz @rest7
  mov rax, [rcx]
  and rax, [rdx]
  mov [r8], rax
  add rcx, 8
  add rdx, 8
  add r8, 8
@rest7:
  and r10, 7
  jz @end
@Lrest:
  mov al, [rcx]
  and al, [rdx]
  mov [r8], al
  inc rcx
  inc rdx
  inc r8
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
const
  cMask = {$if SizeOf(NativeInt) = 4}3{$else}7{$endif};
begin
  pEnd := pA + aCount and (not NativeInt(cMask));
  while pA < pEnd do begin
    PNativeInt(pRes)^ := PNativeInt(pA)^ and PNativeInt(pB)^;
    Inc(pRes, SizeOf(NativeInt));
    Inc(pA, SizeOf(NativeInt));
    Inc(pB, SizeOf(NativeInt));
  end;

  pEnd := pA + (aCount and cMask);
  while pA < pEnd do begin
    pRes^ := pA^ and pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecOr(pA, pB, pRes: PByte; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 4
  jz @rest15
@L:
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  por xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L
@rest15:
  and r10, 15
  jz @end
  mov r9, r10
  shr r9, 3
  jz @rest7
  mov rax, [rcx]
  or rax, [rdx]
  mov [r8], rax
  add rcx, 8
  add rdx, 8
  add r8, 8
@rest7:
  and r10, 7
  jz @end
@Lrest:
  mov al, [rcx]
  or al, [rdx]
  mov [r8], al
  inc rcx
  inc rdx
  inc r8
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
const
  cMask = {$if SizeOf(NativeInt) = 4}3{$else}7{$endif};
begin
  pEnd := pA + aCount and (not NativeInt(cMask));
  while pA < pEnd do begin
    PNativeInt(pRes)^ := PNativeInt(pA)^ or PNativeInt(pB)^;
    Inc(pRes, SizeOf(NativeInt));
    Inc(pA, SizeOf(NativeInt));
    Inc(pB, SizeOf(NativeInt));
  end;

  pEnd := pA + (aCount and cMask);
  while pA < pEnd do begin
    pRes^ := pA^ or pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecXor(pA, pB, pRes: PByte; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 4
  jz @rest15
@L:
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  pxor xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L
@rest15:
  and r10, 15
  jz @end
  mov r9, r10
  shr r9, 3
  jz @rest7
  mov rax, [rcx]
  xor rax, [rdx]
  mov [r8], rax
  add rcx, 8
  add rdx, 8
  add r8, 8
@rest7:
  and r10, 7
  jz @end
@Lrest:
  mov al, [rcx]
  xor al, [rdx]
  mov [r8], al
  inc rcx
  inc rdx
  inc r8
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
const
  cMask = {$if SizeOf(NativeInt) = 4}3{$else}7{$endif};
begin
  pEnd := pA + aCount and (not NativeInt(cMask));
  while pA < pEnd do begin
    PNativeInt(pRes)^ := PNativeInt(pA)^ xor PNativeInt(pB)^;
    Inc(pRes, SizeOf(NativeInt));
    Inc(pA, SizeOf(NativeInt));
    Inc(pB, SizeOf(NativeInt));
  end;

  pEnd := pA + (aCount and cMask);
  while pA < pEnd do begin
    pRes^ := pA^ xor pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecNot(pA, pRes: PByte; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pRes, R8 <- aCount
asm
  mov r9, r8
  shr r8, 4
  jz @rest15
  pcmpeqd xmm1, xmm1
@L:
  movdqu xmm0, [rcx]
  pxor xmm0, xmm1
  movdqu [rdx], xmm0
  add rcx, 16
  add rdx, 16
  dec r8
  jnz @L
@rest15:
  and r9, 15
  jz @end
  mov r8, r9
  shr r8, 3
  jz @rest7
  mov rax, [rcx]
  not rax
  mov [rdx], rax
  add rcx, 8
  add rdx, 8
@rest7:
  and r9, 7
  jz @end
@Lrest:
  mov al, [rcx]
  not al
  mov [rdx], al
  inc rcx
  inc rdx
  dec r9
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
const
  cMask = {$if SizeOf(NativeInt) = 4}3{$else}7{$endif};
begin
  pEnd := pA + aCount and (not NativeInt(cMask));
  while pA < pEnd do begin
    PNativeInt(pRes)^ := not PNativeInt(pA)^;
    Inc(pRes, SizeOf(NativeInt));
    Inc(pA, SizeOf(NativeInt));
  end;

  pEnd := pA + (aCount and cMask);
  while pA < pEnd do begin
    pRes^ := not pA^;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

procedure VecBoolNot(pA, pRes: PByte; aCount: NativeInt);
{$if defined(ASMx64)}
const
  cMask: array [0..15] of Byte = (1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1);
// RCX <- pA, RDX <- pRes, R8 <- aCount
asm
{$ifdef FPC}
  movdqu xmm2, [rip + cMask]
{$else}
  movdqu xmm2, cMask
{$endif}
  mov r9, r8
  shr r8, 4
  jz @rest15
  pcmpeqd xmm1, xmm1
@L:
  movdqu xmm0, [rcx]
  pxor xmm0, xmm1
  pand xmm0, xmm2
  movdqu [rdx], xmm0
  add rcx, 16
  add rdx, 16
  dec r8
  jnz @L
@rest15:
  and r9, 15
  jz @end
  mov r8, r9
  shr r8, 3
  jz @rest7
{$ifdef FPC}
  lea r8, [rip + cMask]
{$else}
  lea r8, cMask
{$endif}
  mov r8, [r8]
  mov rax, [rcx]
  not rax
  and rax, r8
  mov [rdx], rax
  add rcx, 8
  add rdx, 8
@rest7:
  and r9, 7
  jz @end
@Lrest:
  mov al, [rcx]
  not al
  and al, 1
  mov [rdx], al
  inc rcx
  inc rdx
  dec r9
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
const
{$if SizeOf(NativeInt) = 4}
  cBitMask = $01010101;
  cCntMask = 3;
{$else}
  cBitMask = $0101010101010101;
  cCntMask = 7;
{$endif}
begin
  pEnd := pA + aCount and (not NativeInt(cCntMask));
  while pA < pEnd do begin
    PNativeInt(pRes)^ := (not PNativeInt(pA)^) and cBitMask;
    Inc(pRes, SizeOf(NativeInt));
    Inc(pA, SizeOf(NativeInt));
  end;

  pEnd := pA + (aCount and cCntMask);
  while pA < pEnd do begin
    pRes^ := (not pA^) and 1;
    Inc(pRes);
    Inc(pA);
  end;
end;
{$endif}

{$ifdef RANGEON}
   {$R-}
{$endif}

{$ifdef OVERFLOWON}
  {$Q-}
{$endif}

procedure sscal(pX: PSingle; aCount: NativeInt; a: Single);
{$if defined(ASMx86)}
asm
  // EAX <- pData, EDX <- aCount, [EBP + 8] <- aScale
  movd xmm0, [ebp + 8]
  movss xmm1, xmm0
  shufps xmm0, xmm1, 0 // xmm0 <- 4 x scale
  mov ecx, edx
  and edx, 3 // EDX <- rest count
  shr ecx, 2
  jz @rest
@mainLoop:
  movups xmm1, [eax]
  mulps xmm1, xmm0
  movups [eax], xmm1
  add eax, 16
  dec ecx
  jnz @mainLoop

@rest:
  cmp edx, 0
  jz @end
  mov ecx, edx
@restLoop:
  movd xmm1, [eax]
  mulss xmm1, xmm0
  movd [eax], xmm1
  add eax, 4
  dec ecx
  jnz @restLoop
@end:
end;
{$elseif defined(ASMx64)}
asm
  // RCX <- pData, RDX <- aCount, XMM2 <- aScale
  movss xmm0, xmm2
  shufps xmm0, xmm2, 0 // xmm0 <- 4 x scale
  mov rax, rcx // RAX <- pData
  mov rcx, rdx
  and rdx, 3 // RDX <- rest count
  shr rcx, 2
  jz @rest
@mainLoop:
  movups xmm1, [rax]
  mulps xmm1, xmm0
  movups [rax], xmm1
  add rax, 16
  dec rcx
  jnz @mainLoop

@rest:
  cmp rdx, 0
  jz @end
  mov rcx, rdx
@restLoop:
  movd xmm1, [rax]
  mulss xmm1, xmm0
  movd [rax], xmm1
  add rax, 4
  dec rcx
  jnz @restLoop
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pX) + aCount * SizeOf(Single);
  while PByte(pX) < pEnd do begin
    PX^ := a * pX^;
    Inc(pX);
  end;
end;
{$endif}

procedure dscal(pX: PDouble; aCount: NativeInt; a: Double);
{$if defined(ASMx86)}
asm
  // EAX <- pData, EDX <- aCount, [EBP + 8] <- aScale
  movddup xmm0, [ebp + 8] // xmm0 <- 2 x a
  mov ecx, edx
  shr ecx, 3
  jz @rest

@L:
  movupd xmm1, [eax]
  mulpd xmm1, xmm0
  movupd [eax], xmm1
  add eax, 16

  movupd xmm1, [eax]
  mulpd xmm1, xmm0
  movupd [eax], xmm1
  add eax, 16

  movupd xmm1, [eax]
  mulpd xmm1, xmm0
  movupd [eax], xmm1
  add eax, 16

  movupd xmm1, [eax]
  mulpd xmm1, xmm0
  movupd [eax], xmm1
  add eax, 16
  dec ecx
  jnz @L

@rest:
  mov ecx, edx
  and ecx, 7
  jz @end

@RL:
  movq xmm1, [eax]
  mulsd xmm1, xmm0
  movq [eax], xmm1
  add eax, 8
  dec ecx
  jnz @RL

@end:
end;
{$else}
var pEnd, pEndu: PByte;
begin
  pEnd := PByte(pX) + aCount * cF64Sz;
  pEndu := PByte(pX) + (aCount and (not NativeInt(3))) * cF64Sz;
  while PByte(pX) < pEndu do begin
    pX^ := a * pX^;
    Inc(pX);
    pX^ := a * pX^;
    Inc(pX);
    pX^ := a * pX^;
    Inc(pX);
    pX^ := a * pX^;
    Inc(pX);
  end;
  while PByte(pX) < pEnd do begin
    pX^ := a * pX^;
    Inc(pX);
  end;
end;
{$endif}

procedure scopy(pX, pY: PSingle; aCount, XStep, YStep: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pX, EDX <- pY, ECX <- aCount, [EBP + 8] <- YStep, [EBP + 12] <- XStep
  push esi
  push edi
  push ebx

  mov esi, eax
  mov edi, edx
  mov eax, [ebp + 12]
  shl eax, 2 // EAX <- XStep * SizeOf(Single)
  mov edx, [ebp + 8]
  shl edx, 2 // EDX <- YStep * SizeOf(Single)
  mov [ebp + 8], ecx

  and eax, eax
  jz @ccopy

  shr ecx, 2
  jz @rest
@L:
  mov ebx, [esi]
  mov [edi], ebx
  add esi, eax
  add edi, edx

  mov ebx, [esi]
  mov [edi], ebx
  add esi, eax
  add edi, edx

  mov ebx, [esi]
  mov [edi], ebx
  add esi, eax
  add edi, edx

  mov ebx, [esi]
  mov [edi], ebx
  add esi, eax
  add edi, edx
  dec ecx
  jnz @L

@rest:
  mov ecx, [ebp + 8]
  and ecx, 3
  jz @end
@Lrest:
  mov ebx, [esi]
  mov [edi], ebx
  add esi, eax
  add edi, edx
  dec ecx
  jnz @Lrest

  jmp @end

@ccopy: // single value -> Y
  mov ebx, [esi]
  shr ecx, 2
  jz @rest
@cL:
  mov [edi], ebx
  add edi, edx
  mov [edi], ebx
  add edi, edx
  mov [edi], ebx
  add edi, edx
  mov [edi], ebx
  add edi, edx
  dec ecx
  jnz @cL

@crest:
  mov ecx, [ebp + 8]
  and ecx, 3
  jz @end
@cLrest:
  mov [edi], ebx
  add edi, edx
  dec ecx
  jnz @cLrest

@end:
  pop ebx
  pop edi
  pop esi
end;
{$else}
var pEnd, pEndu: PByte;
    s: Single;
begin
  if (XStep = 1) and (YStep = 1) then begin
    Move(pX^, pY^, aCount * cF32Sz);
    exit;
  end;

  pEnd := PByte(pY) + aCount * YStep * cF32Sz;
  pEndu := PByte(pY) + (aCount and (not NativeInt(3))) * YStep * cF32Sz;

  if XStep = 0 then begin
    s := pX^;
    while PByte(pY) <> pEndu do begin
      pY^ := s;
      Inc(pY, YStep);
      pY^ := s;
      Inc(pY, YStep);
      pY^ := s;
      Inc(pY, YStep);
      pY^ := s;
      Inc(pY, YStep);
    end;
    while PByte(pY) <> pEnd do begin
      pY^ := s;
      Inc(pY, YStep);
    end;
    exit;
  end;

  while PByte(pY) <> pEndu do begin
    pY^ := pX^;
    Inc(pX, XStep);
    Inc(pY, YStep);
    pY^ := pX^;
    Inc(pX, XStep);
    Inc(pY, YStep);
    pY^ := pX^;
    Inc(pX, XStep);
    Inc(pY, YStep);
    pY^ := pX^;
    Inc(pX, XStep);
    Inc(pY, YStep);
  end;
  while PByte(pY) <> pEnd do begin
    pY^ := pX^;
    Inc(pX, XStep);
    Inc(pY, YStep);
  end;
end;
{$endif}

procedure dcopy(pX, pY: PDouble; aCount, XStep, YStep: NativeInt);
var pEnd, pEndu: PByte;
    s: Double;
begin
  if (XStep = 1) and (YStep = 1) then begin
    Move(pX^, pY^, aCount * cF64Sz);
    exit;
  end;

  pEnd := PByte(pY) + aCount * YStep * cF64Sz;
  pEndu := PByte(pY) + (aCount and (not NativeInt(3))) * YStep * cF64Sz;

  if XStep = 0 then begin
    s := pX^;
    while PByte(pY) <> pEndu do begin
      pY^ := s;
      Inc(pY, YStep);
      pY^ := s;
      Inc(pY, YStep);
      pY^ := s;
      Inc(pY, YStep);
      pY^ := s;
      Inc(pY, YStep);
    end;
    while PByte(pY) <> pEnd do begin
      pY^ := s;
      Inc(pY, YStep);
    end;
    exit;
  end;

  while PByte(pY) <> pEndu do begin
    pY^ := pX^;
    Inc(pX, XStep);
    Inc(pY, YStep);
    pY^ := pX^;
    Inc(pX, XStep);
    Inc(pY, YStep);
    pY^ := pX^;
    Inc(pX, XStep);
    Inc(pY, YStep);
    pY^ := pX^;
    Inc(pX, XStep);
    Inc(pY, YStep);
  end;
  while PByte(pY) <> pEnd do begin
    pY^ := pX^;
    Inc(pX, XStep);
    Inc(pY, YStep);
  end;
end;

procedure axpy(const a: Double; pX, pY: PDouble; aCount: NativeInt);
{$if defined(ASMx86)}
//EAX <- pX, EDX <- pY, ECX <- aCount, [EBP + 8] <- a
const OneVal: Double = 1.0;
asm
  push esi
  push edi
  mov esi, eax
  mov edi, edx
  mov eax, ecx
  movddup xmm2, [ebp + 8]  // xmm2 <- (a, a)

  movsd xmm1, [OneVal] // Move constant 1.0 to XMM1 register
  comisd xmm2, xmm1      // Compare 'a' to 1.0
  je @A1            // Jump if ZF is set (values are equal)

  shr ecx, 2
  jz @rest
@L:
  movupd xmm0, [esi]
  movupd xmm1, [edi]
  mulpd xmm0, xmm2 // xmm0 <- a * x
  addpd xmm0, xmm1 // xmm0 <- a * x + y
  movupd [edi], xmm0
  add esi, 16
  add edi, 16

  movupd xmm0, [esi]
  movupd xmm1, [edi]
  mulpd xmm0, xmm2
  addpd xmm0, xmm1
  movupd [edi], xmm0
  add esi, 16
  add edi, 16

  dec ecx
  jnz @L

@rest:
  and eax, 3
  jz @end
  mov ecx, eax
@Lr:
  movsd xmm0, [esi]
  movsd xmm1, [edi]
  mulsd xmm0, xmm2
  addsd xmm0, xmm1
  movsd [edi], xmm0
  add esi, 8
  add edi, 8
  dec ecx
  jnz @Lr

  jmp @end;

@A1:
  shr ecx, 2
  jz @restA1
@LA1:
  movupd xmm0, [esi]
  movupd xmm1, [edi]
  addpd xmm0, xmm1 // xmm0 <- x + y
  movupd [edi], xmm0
  add esi, 16
  add edi, 16

  movupd xmm0, [esi]
  movupd xmm1, [edi]
  addpd xmm0, xmm1
  movupd [edi], xmm0
  add esi, 16
  add edi, 16

  dec ecx
  jnz @LA1

@restA1:
  and eax, 3
  jz @end
  mov ecx, eax
@LrA1:
  movsd xmm0, [esi]
  movsd xmm1, [edi]
  addsd xmm0, xmm1
  movsd [edi], xmm0
  add esi, 8
  add edi, 8
  dec ecx
  jnz @LrA1

@end:
  pop edi
  pop esi
end;
{$elseif defined(ASMx64)}
{$ifdef FPC}{$CODEALIGN PROC=16}{$else}{$CODEALIGN 16}{$endif}
asm
  // XMM0 <- a, RDX <- pX, R8 <- pY, R9 <- aCount
  mov rcx, r9
  shr rcx, 2
  jz @rest
{$ifdef AVX}
  vbroadcastsd ymm0, xmm0
@L:
  vmovups ymm1, [rdx] // ymm1 <- x
  vmovups ymm2, [r8] // ymm2 <- y
  vmulpd ymm1, ymm1, ymm0 // ymm1 <- a * x
  vaddpd ymm1, ymm1, ymm2 // ymm1 <- a * x + y
  vmovups [r8], ymm1
  add rdx, 32
  add r8, 32
  dec rcx
  jnz @L

  vzeroupper
{$else}
  movddup xmm0, xmm0
@L:
  movupd xmm1, [rdx]
  movupd xmm2, [r8]
  mulpd xmm1, xmm0 // xmm0 <- a * x
  addpd xmm1, xmm2 // xmm0 <- a * x + y
  movupd [r8], xmm1
  add rdx, 16
  add r8, 16

  movupd xmm1, [rdx]
  movupd xmm2, [r8]
  mulpd xmm1, xmm0
  addpd xmm1, xmm2
  movupd [r8], xmm1
  add rdx, 16
  add r8, 16

  dec rcx
  jnz @L
{$endif}

@rest:
  and r9, 3
  jz @end
@Lr:
  movsd xmm1, [rdx]
  movsd xmm2, [r8]
  mulsd xmm1, xmm0
  addsd xmm1, xmm2
  movsd [r8], xmm1
  add rdx, 8
  add r8, 8
  dec r9
  jnz @Lr

  jmp @end;
@end:
end;
{$else}
var pEnd, pEndu: PByte;
begin
  pEnd := PByte(pX) + aCount * SizeOf(Double);
  pEndu := PByte(pX) + (aCount and (not NativeInt(3))) * SizeOf(Double);
  if a = 1 then begin
    while PByte(pX) < pEndu do begin
      pY^ := pX^ + pY^;
      Inc(pX);
      Inc(pY);
      pY^ := pX^ + pY^;
      Inc(pX);
      Inc(pY);
      pY^ := pX^ + pY^;
      Inc(pX);
      Inc(pY);
      pY^ := pX^ + pY^;
      Inc(pX);
      Inc(pY);
    end;
    while PByte(pX) < pEnd do begin
      pY^ := pX^ + pY^;
      Inc(pX);
      Inc(pY);
    end;
  end else begin
    while PByte(pX) < pEndu do begin
      pY^ := a * pX^ + pY^;
      Inc(pX);
      Inc(pY);
      pY^ := a * pX^ + pY^;
      Inc(pX);
      Inc(pY);
      pY^ := a * pX^ + pY^;
      Inc(pX);
      Inc(pY);
      pY^ := a * pX^ + pY^;
      Inc(pX);
      Inc(pY);
    end;
    while PByte(pX) < pEnd do begin
      pY^ := a * pX^ + pY^;
      Inc(pX);
      Inc(pY);
    end;
  end;
end;
{$endif}

procedure axpy(const a: Single; pX, pY: PSingle; aCount: NativeInt);
{$if defined(ASMx86)}
//EAX <- pX, EDX <- pY, ECX <- aCount, [EBP + 8] <- a
asm
  push esi
  push edi
  mov esi, eax
  mov edi, edx
  mov eax, ecx
  shr ecx, 2
  movd xmm1, [ebp + 8]
  movss xmm2, xmm1
  jz @rest
  shufps xmm2, xmm1, 0 // xmm2 <- (a, a, a, a)
@L:
  movupd xmm0, [esi]
  movupd xmm1, [edi]
  mulps xmm0, xmm2 // xmm0 <- a * x
  addps xmm0, xmm1 // xmm0 <- a * x + y
  movups [edi], xmm0
  add esi, 16
  add edi, 16
  dec ecx
  jnz @L

@rest:
  and eax, 3
  jz @end
  mov ecx, eax
@Lrest:
  movss xmm0, [esi]
  movss xmm1, [edi]
  mulss xmm0, xmm2
  addss xmm0, xmm1
  movd [edi], xmm0
  add esi, 4
  add edi, 4
  dec ecx
  jnz @Lrest

@end:
  pop edi
  pop esi
end;
{$elseif defined(ASMx64)}
{$ifdef FPC}{$CODEALIGN PROC=16}{$else}{$CODEALIGN 16}{$endif}
asm
  // XMM0 <- a, RDX <- pX, R8 <- pY, R9 <- aCount
  mov rax, r8 // (RAX, RDX) <- (pY, pX)
  mov rcx, r9
{$ifdef AVX}
  shr rcx, 3
  jz @rest
  vbroadcastss ymm0, xmm0
@L:
  vmovups ymm1, [rdx] // ymm1 <- x
  vmovups ymm2, [rax] // ymm2 <- y
  vmulps ymm1, ymm1, ymm0 // ymm1 <- a * x
  vaddps ymm1, ymm1, ymm2 // ymm1 <- a * x + y
  vmovups [rax], ymm1
  add rax, 32
  add rdx, 32
  dec rcx
  jnz @L

  vzeroupper
@rest:
  and r9, 7
{$else}
  movss xmm2, xmm0
  shr rcx, 2
  jz @rest
  shufps xmm0, xmm0, 0  // xmm0 <- (a, a, a, a)
@L:
  movupd xmm1, [rdx] // xmm0 <- x
  movupd xmm2, [rax] // xmm1 <- y
  mulps xmm1, xmm0 // xmm0 <- a * x
  addps xmm1, xmm2 // xmm0 <- a * x + y
  movups [rax], xmm1
  add rax, 16
  add rdx, 16
  dec rcx
  jnz @L

@rest:
  and r9, 3
{$endif}
  jz @end
  mov rcx, r9
@Lrest:
  movss xmm1, [rdx]
  movss xmm2, [rax]
  mulss xmm1, xmm0
  addss xmm1, xmm2
  movd [rax], xmm1
  add rax, 4
  add rdx, 4
  dec rcx
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pX) + aCount * SizeOf(Single);
  while PByte(pX) < pEnd do begin
    pY^  := a * pX^  + pY^;
    Inc(pX);
    Inc(pY);
  end;
end;
{$endif}

procedure axpy(const a: TCmplx128; pX, pY: PCmplx128; aCount: NativeInt);
{$if defined(ASMx86)}
//EAX <- @a, EDX <- pX, ECX <- pY, [EBP + 8] <- aCount
asm
  movddup xmm3, [eax] // xmm3 <- (ar, ar)
  movddup xmm4, [eax + 8] // xmm4 <- (ai, ai)
  mov eax, ecx // EAX <- pY
  mov ecx, [ebp + 8]
  shr ecx, 1
  cmp ecx, 0
  jz @rest
@L:
  movupd xmm0, [edx]  // xmm0 <- (xr, xi)
  movapd xmm1, xmm3
  movapd xmm2, xmm4
  mulpd xmm1, xmm0   // xmm1 <- (xr*ar, xi*ar)
  mulpd xmm2, xmm0   // xmm2 <- (xr*ai, xi*ai)
  shufpd xmm2, xmm2, 1 // xmm3 <- (xi*ai, xr*ai)
  addsubpd xmm1, xmm2 // xmm1 <- a * x
  movupd xmm0, [eax]  // xmm0 <- y
  addpd xmm0, xmm1    // xmm0 <- y + a * x
  movupd [eax], xmm0  // y <- y + a * y
  add eax, 16
  add edx, 16

  movupd xmm0, [edx]
  movapd xmm1, xmm3
  movapd xmm2, xmm4
  mulpd xmm1, xmm0
  mulpd xmm2, xmm0
  shufpd xmm2, xmm2, 1
  addsubpd xmm1, xmm2
  movupd xmm0, [eax]
  addpd xmm0, xmm1
  movupd [eax], xmm0
  add eax, 16
  add edx, 16

  dec ecx
  jnz @L

@rest:
  mov ecx, [ebp + 8]
  and ecx, 1
  jz @end

  movupd xmm0, [edx]
  movapd xmm1, xmm3
  movapd xmm2, xmm4
  mulpd xmm1, xmm0
  mulpd xmm2, xmm0
  shufpd xmm2, xmm2, 1
  addsubpd xmm1, xmm2
  movupd xmm0, [eax]
  addpd xmm0, xmm1
  movupd [eax], xmm0
@end:
end;
{$elseif defined(ASMx64)}
{$ifdef FPC}{$CODEALIGN PROC=16}{$else}{$CODEALIGN 16}{$endif}
// RCX <- @a, RDX <- pX, R8 <- pY, R9 <- aCount
asm
{$ifdef AVX}
  vbroadcastsd ymm3, [rcx]     // ymm3 <- (ar, ar, ar, ar)
  vbroadcastsd ymm4, [rcx + 8] // ymm4 <- (ai, ai, ai, ai)
{$else}
  movddup xmm3, [rcx] // xmm3 <- (ar, ar)
  movddup xmm4, [rcx + 8] // xmm4 <- (ai, ai)
{$endif}
  mov rcx, r9
  shr rcx, 1
  cmp rcx, 0
  jz @rest
{$ifdef AVX}
@L:
  vmovups ymm0, [rdx] // ymm0 <- (xr[i], xi[i], xr[i+1], xi[i+1])
  vmovaps ymm1, ymm3
  vmovaps ymm2, ymm4
  vmulpd ymm1, ymm1, ymm0
  vmulpd ymm2, ymm2, ymm0
  vshufpd ymm2, ymm2, ymm2, 5
  vaddsubpd ymm1, ymm1, ymm2
  vmovupd ymm0, [r8]
  vaddpd ymm0, ymm0, ymm1
  vmovupd [r8], ymm0
  add rdx, 32
  add r8, 32
  dec rcx
  jnz @L
{$else}
@L:
  movupd xmm0, [rdx]  // xmm0 <- (xr, xi)
  movapd xmm1, xmm3
  movapd xmm2, xmm4
  mulpd xmm1, xmm0   // xmm1 <- (xr*ar, xi*ar)
  mulpd xmm2, xmm0   // xmm2 <- (xr*ai, xi*ai)
  shufpd xmm2, xmm2, 1 // xmm3 <- (xi*ai, xr*ai)
  addsubpd xmm1, xmm2 // xmm1 <- a * x
  movupd xmm0, [r8]  // xmm0 <- y
  addpd xmm0, xmm1    // xmm0 <- y + a * x
  movupd [r8], xmm0  // y <- y + a * y
  add rdx, 16
  add r8, 16

  movupd xmm0, [rdx]
  movapd xmm1, xmm3
  movapd xmm2, xmm4
  mulpd xmm1, xmm0
  mulpd xmm2, xmm0
  shufpd xmm2, xmm2, 1
  addsubpd xmm1, xmm2
  movupd xmm0, [r8]
  addpd xmm0, xmm1
  movupd [r8], xmm0
  add rdx, 16
  add r8, 16

  dec rcx
  jnz @L
{$endif}

@rest:
{$ifdef AVX}
  vzeroupper
{$endif}
  and r9, 1
  jz @end

  movupd xmm0, [rdx]
  movapd xmm1, xmm3
  movapd xmm2, xmm4
  mulpd xmm1, xmm0
  mulpd xmm2, xmm0
  shufpd xmm2, xmm2, 1
  addsubpd xmm1, xmm2
  movupd xmm0, [r8]
  addpd xmm0, xmm1
  movupd [r8], xmm0
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pX) + aCount * SizeOf(TCmplx128);

  if (a.Re = 1) and (a.Im = 0) then begin
    while PByte(pX) < pEnd do begin
      with pY^ do begin
        Re := Re + pX^.Re;
        Im := Im + pX^.Im;
      end;
      Inc(pX);
      Inc(pY);
    end;
  end else begin
    while PByte(pX) < pEnd do begin
      with pY^ do begin
        Re := Re + pX^.Re * a.Re - pX^.Im * a.Im;
        Im := Im + pX^.Re * a.Im + pX^.Im * a.Re;
      end;
      Inc(pX);
      Inc(pY);
    end;
  end;
end;
{$endif}

procedure dot(pX, pY: PSingle; aCount: NativeInt; out aRes: Single);
{$if defined(ASMx86)}
asm
  test ecx, ecx
  jns @begin
  call RaiseNegativeLength
@begin:
  push edi
  push esi

  mov esi, eax         // Move pA to ESI (source pointer A)
  mov edi, edx         // Move pB to EDI (source pointer B)

  xorps xmm0, xmm0    // Clear accumulator

  // Check alignment
  test esi, 15
  test edi, 15
  jnz @Unaligned      // Jump if either pointer is unaligned

  // Process 8 elements per loop (aligned memory)
  mov eax, ecx
  shr ecx, 3          // Divide count by 8
  jz @Remainder

@LoopAligned:
  prefetchnta [esi+64] // Prefetch next cache line from pA
  prefetchnta [edi+64] // Prefetch next cache line from pB

  movups xmm1, [esi]
  movups xmm2, [edi]
  mulps xmm1, xmm2 // xmm0 <- X * Y
  addps xmm0, xmm1
  add esi, 16
  add edi, 16

  movups xmm1, [esi]
  movups xmm2, [edi]
  mulps xmm1, xmm2 // xmm0 <- X * Y
  addps xmm0, xmm1
  add esi, 16
  add edi, 16

  dec ecx
  jnz @LoopAligned

  jmp @Remainder      // Jump to handle remaining elements

@Unaligned:
  mov eax, ecx
  shr ecx, 3          // Divide count by 8
  jz @Remainder

@LoopUnaligned:
  prefetchnta [esi+64] // Prefetch next cache line from pA
  prefetchnta [edi+64] // Prefetch next cache line from pB

  movups xmm1, [esi]
  movups xmm2, [edi]
  mulps xmm1, xmm2 // xmm0 <- X * Y
  addps xmm0, xmm1
  add esi, 16
  add edi, 16

  movups xmm1, [esi]
  movups xmm2, [edi]
  mulps xmm1, xmm2 // xmm0 <- X * Y
  addps xmm0, xmm1
  add esi, 16
  add edi, 16

  dec ecx
  jnz @LoopUnaligned

@Remainder:
  // Process remaining elements (1-7)
  and eax, 7          // Get remainder count
  jz @Finish

  xorps xmm1, xmm1  // Clear xmm1 for scalar sum
@ScalarLoop:
  movss xmm2, [esi] // Load single pA[i]
  movss xmm3, [edi] // Load single pB[i]
  mulss xmm2, xmm3  // Multiply
  addss xmm1, xmm2  // Accumulate

  add esi, 4
  add edi, 4
  dec eax
  jnz @ScalarLoop

  addss xmm0, xmm1  // Add scalar sum to vector sum

@Finish:
  // Horizontal sum of xmm0
  movhlps xmm1, xmm0
  addps xmm0, xmm1
  movaps xmm1, xmm0
  shufps xmm1, xmm1, 1
  addss xmm0, xmm1

  mov eax, [ebp + 8]  // Load aResult pointer from stack
  movss [eax], xmm0 // Store result in aResult

  pop esi
  pop edi
end;
{$elseif defined(ASMx64)}
{$ifdef FPC}
  {$CODEALIGN PROC=16}
{$else}
  {$ifdef FPC}{$CODEALIGN PROC=16}{$else}{$CODEALIGN 16}{$endif}
{$endif}
//RCX <- pA, RDX <- pB, R8 <- aCount, R9 <- pRes
asm
  test r8, r8
  jns @begin
  sub rsp, 40
  call RaiseNegativeLength
@begin:
  push rsi
  push rdi
  mov rsi, rcx
  mov rdi, rdx
  mov rcx, r8
  xorpd xmm0, xmm0
  shr rcx, 3
  jz @rest

{$ifdef AVX}
  vxorpd ymm0, ymm0, ymm0
@L:
  vmovups ymm1, [rsi]
  vmovups ymm2, [rdi]
  vmulps ymm1, ymm1, ymm2 // ymm1 <- X * Y
  vaddps ymm0, ymm0, ymm1
  add rsi, 32
  add rdi, 32
  dec rcx
  jnz @L

  vextractf128 xmm1, ymm0, 1
  vaddps xmm0, xmm0, xmm1

  vzeroupper
{$else}
@L:
  movups xmm1, [rsi]
  movups xmm2, [rdi]
  mulps xmm1, xmm2 // xmm0 <- X * Y
  addps xmm0, xmm1
  add rsi, 16
  add rdi, 16

  movups xmm1, [rsi]
  movups xmm2, [rdi]
  mulps xmm1, xmm2 // xmm0 <- X * Y
  addps xmm0, xmm1
  add rsi, 16
  add rdi, 16

  dec rcx
  jnz @L
{$endif}

  // Horizontal sum of xmm0
  movhlps xmm1, xmm0
  addps xmm0, xmm1
  movaps xmm1, xmm0
  shufps xmm1, xmm1, 1
  addss xmm0, xmm1

@rest:
  and r8, 7
  jz @end

@Lrest:
  movss xmm1, [rsi]
  movss xmm2, [rdi]
  mulss xmm1, xmm2
  addss xmm0, xmm1
  add rsi, 4
  add rdi, 4
  dec r8
  jnz @Lrest

@end:
  movss [r9], xmm0

  pop rdi
  pop rsi
end;
{$else}
var pEnd: PByte;
begin
  aRes := 0;
  pEnd := PByte(pX) + aCount * SizeOf(Single);
  while PByte(pX) < pEnd do begin
    aRes := aRes + pX^ * pY^;
    Inc(pX);
    Inc(pY);
  end;
end;
{$endif}

procedure dot(pX, pY: PDouble; aCount: NativeInt; out aRes: Double);
{$if defined(ASMx86)}
//EAX <- pX, EDX <- pY, ECX <- aCount; [EBP + 8] <- aRes
asm
  test ecx, ecx
  jns @begin
  call RaiseNegativeLength
@begin:
  push esi
  push edi
  mov esi, eax
  mov edi, edx
  mov eax, ecx
  xorpd xmm0, xmm0
  shr ecx, 1
  jz @rest
@L:
  movupd xmm1, [esi]
  movupd xmm2, [edi]
  mulpd xmm1, xmm2 // xmm0 <- X * Y
  addpd xmm0, xmm1
  add esi, 16
  add edi, 16
  dec ecx
  jnz @L

@rest:
  and eax, 1
  jz @end

  movsd xmm1, [esi]
  movsd xmm2, [edi]
  mulsd xmm1, xmm2
  addsd xmm0, xmm1

@end:
  movhlps xmm1, xmm0
  addsd xmm0, xmm1
  mov eax, [ebp + 8]
  movlpd [eax], xmm0

  pop edi
  pop esi
end;
{$elseif defined(ASMx64)}
//RCX <- pX, RDX <- pY, R8 <- aCount; R9 <- aRes
asm
  test r8, r8
  jns @begin
  sub rsp, 40
  call RaiseNegativeLength
@begin:
  mov rax, rcx
  mov rcx, r8
  xorpd xmm0, xmm0
  shr rcx, 2
  jz @rest

{$ifdef AVX}
  vxorpd ymm0, ymm0, ymm0
@L:
  vmovupd ymm1, [rax]
  vmovupd ymm2, [rdx]
  vmulpd ymm1, ymm1, ymm2 // ymm1 <- X * Y
  vaddpd ymm0, ymm0, ymm1
  add rax, 32
  add rdx, 32
  dec rcx
  jnz @L

  vextractf128 xmm1, ymm0, 1
  vaddpd xmm0, xmm0, xmm1

  vzeroupper
{$else}
  xorps xmm3, xmm3
@L:
  movupd xmm1, [rax]
  movupd xmm2, [rdx]
  mulpd xmm1, xmm2
  addpd xmm0, xmm1

  movupd xmm4, [rax + 16]
  movupd xmm5, [rdx + 16]
  mulpd xmm4, xmm5
  addpd xmm3, xmm4

  add rax, 32
  add rdx, 32
  dec rcx
  jnz @L

  addpd xmm0, xmm3
{$endif}
@rest:
  and r8, 3
  jz @end
@Lrest:
  movsd xmm1, [rax]
  movsd xmm2, [rdx]
  mulsd xmm1, xmm2
  addsd xmm0, xmm1
  add rax, 8
  add rdx, 8
  dec r8
  jnz @Lrest

@end:
  movhlps xmm1, xmm0
  addsd xmm0, xmm1
  movlpd [r9], xmm0
end;
{$else}
var pEnd: PByte;
begin
  aRes := 0;
  pEnd := PByte(pX) + aCount * SizeOf(Double);
  while PByte(pX) < pEnd do begin
    aRes := aRes + pX^ * pY^;
    Inc(pX);
    Inc(pY);
  end;
end;
{$endif}

procedure dot(pX, pY: PCmplx128; aCount: NativeInt; out aRes: TCmplx128);
{$if defined(ASMx86)}
//EAX <- pX, EDX <- pY, ECX <- aCount; [EBP + 8] <- aRes
asm
  xorpd xmm0, xmm0
  test ecx, ecx
  jns @L
  call RaiseNegativeLength
@L:
  movddup xmm2, [eax]     // xmm2 <- (ar, ar)
  movddup xmm3, [eax + 8] // xmm3 <- (ai, ai)
  movupd xmm1, [edx]      // xmm1 <- (br, bi)
  mulpd xmm2, xmm1        // xmm2 <- (br*ar, bi*ar)
  mulpd xmm3, xmm1        // xmm3 <- (br*ai, bi*ai)
  pshufd xmm3, xmm3, $4e  // xmm3 <- (bi*ai, br*ai)
  addsubpd xmm2, xmm3     // xmm2 <- a * b
  addpd xmm0, xmm2
  add eax, 16
  add edx, 16
  dec ecx
  jnz @L

  mov eax, [ebp + 8]
  movupd [eax], xmm0
end;
{$elseif defined(ASMx64)}
// RCX <- pX, RDX <- pY, R8 <- aCount, R9 <- @aRes
asm
  xorpd xmm0, xmm0
  test r8, r8
  jns @L
  sub rsp, 40
  call RaiseNegativeLength
@L:
  movddup xmm2, [rcx]     // xmm2 <- (ar, ar)
  movddup xmm3, [rcx + 8] // xmm3 <- (ai, ai)
  movupd xmm1, [rdx]      // xmm1 <- (br, bi)
  mulpd xmm2, xmm1        // xmm2 <- (br*ar, bi*ar)
  mulpd xmm3, xmm1        // xmm3 <- (br*ai, bi*ai)
  pshufd xmm3, xmm3, $4e  // xmm3 <- (bi*ai, br*ai)
  addsubpd xmm2, xmm3     // xmm2 <- a * b
  addpd xmm0, xmm2
  add rcx, 16
  add rdx, 16
  dec r8
  jnz @L

  movupd [r9], xmm0
end;
{$else}
var pEnd: PByte;
begin
  aRes.Init(0, 0);
  pEnd := PByte(pX) + aCount * SizeOf(TCmplx128);
  while PByte(pX) < pEnd do begin
    with aRes do begin
      Re := Re + pX^.Re * pY^.Re - pX^.Im * pY^.Im;
      Im := Im + pX^.Re * pY^.Im + pX^.Im * pY^.Re;
    end;
    Inc(pX);
    Inc(pY);
  end;
end;
{$endif}

function sdot(aN: NativeInt; pX: PByte; aXInc: NativeInt; pY: PByte; aYInc: NativeInt): Single;
var I: NativeInt;
begin
  if (aXInc <> SizeOf(Single)) or (aYInc <> SizeOf(Single)) then begin
    Result := 0;
    I := 0;
    while aN - I >= 4 do begin
      Result := Result + PSingle(pX)^ * PSingle(pY)^;
      Inc(pX, aXInc);
      Inc(pY, aYInc);
      Result := Result + PSingle(pX)^ * PSingle(pY)^;
      Inc(pX, aXInc);
      Inc(pY, aYInc);
      Result := Result + PSingle(pX)^ * PSingle(pY)^;
      Inc(pX, aXInc);
      Inc(pY, aYInc);
      Result := Result + PSingle(pX)^ * PSingle(pY)^;
      Inc(pX, aXInc);
      Inc(pY, aYInc);
      Inc(I, 4);
    end;
    while I < aN do begin
      Result := Result + PSingle(pX)^ * PSingle(pY)^;
      Inc(pX, aXInc);
      Inc(pY, aYInc);
      Inc(I);
    end;
  end else
    dot(PSingle(pX), PSingle(pY), aN, Result);
end;

function ddot(aN: NativeInt; pX: PByte; aXInc: NativeInt; pY: PByte; aYInc: NativeInt): Double;
var I: NativeInt;
begin
  if (aXInc <> SizeOf(Double)) or (aYInc <> SizeOf(Double)) then begin
    Result := 0;
    I := 0;
    while aN - I >= 4 do begin
      Result := Result + PDouble(pX)^ * PDouble(pY)^;
      Inc(pX, aXInc);
      Inc(pY, aYInc);
      Result := Result + PDouble(pX)^ * PDouble(pY)^;
      Inc(pX, aXInc);
      Inc(pY, aYInc);
      Result := Result + PDouble(pX)^ * PDouble(pY)^;
      Inc(pX, aXInc);
      Inc(pY, aYInc);
      Result := Result + PDouble(pX)^ * PDouble(pY)^;
      Inc(pX, aXInc);
      Inc(pY, aYInc);
      Inc(I, 4);
    end;
    while I < aN do begin
      Result := Result + PDouble(pX)^ * PDouble(pY)^;
      Inc(pX, aXInc);
      Inc(pY, aYInc);
      Inc(I);
    end;
  end else
    dot(PDouble(pX), PDouble(pY), aN, Result);
end;

procedure dot2x2(pR00, pR01, pR10, pR11: PDouble; aCount: NativeInt;
  out D00, D01, D10, D11: Double);
{$if defined(ASMx64)}
// RCX <- pR00, RDX <- pR01, R8 <- pR10, R9 <- pR11, [RBP + $30] <- aCount,
// [RBP + $38] <- @D00, [RBP + $40] <- @D01, [RBP + $48] <- @D10, [RBP + $50] <- @D11
asm
{$ifdef FPC}
  mov rax, aCount
{$else}
  mov rax, [rbp + $30]
{$endif}
  test rax, rax
  jns @begin
  sub rsp, 32 // shadow space; the RBP stack frame already aligns RSP
  call RaiseNegativeLength
@begin:
  sub rsp, 64 // 64 for xmm6..xmm9 backup
  movdqu [rsp], xmm6
  movdqu [rsp + 16], xmm7
  movdqu [rsp + 32], xmm8
  movdqu [rsp + 48], xmm9

{$ifdef AVX}
  vxorpd ymm4, ymm4, ymm4
  vxorpd ymm5, ymm5, ymm5
  vxorpd ymm6, ymm6, ymm6
  vxorpd ymm7, ymm7, ymm7
  shr rax, 2
  jz @reduce
@L:
  vmovupd ymm0, [rcx]    // ymm0 <- pR00[i:i+3]
  vmovupd ymm1, [rdx]    // ymm1 <- pR01[i:i+3]
  vmovupd ymm2, [r8]     // ymm2 <- pR10[i:i+3]
  vmovupd ymm3, [r9]     // ymm3 <- pR11[i:i+3]

  vmulpd ymm8, ymm0, ymm2
  vmulpd ymm9, ymm0, ymm3
  vmulpd ymm0, ymm1, ymm2
  vmulpd ymm1, ymm1, ymm3

  vaddpd ymm4, ymm4, ymm8
  vaddpd ymm5, ymm5, ymm9
  vaddpd ymm6, ymm6, ymm0
  vaddpd ymm7, ymm7, ymm1

  add rcx, 32
  add rdx, 32
  add r8, 32
  add r9, 32
  dec rax
  jnz @L

@reduce:
  vextractf128 xmm0, ymm4, 1
  vextractf128 xmm1, ymm5, 1
  vextractf128 xmm2, ymm6, 1
  vextractf128 xmm3, ymm7, 1
  vaddpd xmm4, xmm4, xmm0
  vaddpd xmm5, xmm5, xmm1
  vaddpd xmm6, xmm6, xmm2
  vaddpd xmm7, xmm7, xmm3

  vzeroupper
{$else}
  xorpd xmm4, xmm4
  xorpd xmm5, xmm5
  xorpd xmm6, xmm6
  xorpd xmm7, xmm7
  shr rax, 1
  jz @rest
@L:
  movupd xmm0, [rcx]      // xmm0 <- pR00[i:i+1]
  movupd xmm1, [rdx]      // xmm1 <- pR01[i:i+1]
  movupd xmm2, [r8]       // xmm2 <- pR10[i:i+1]
  movupd xmm3, [r9]       // xmm3 <- pR11[i:i+1]

  movapd xmm8, xmm0
  movapd xmm9, xmm1

  mulpd xmm0, xmm2
  mulpd xmm8, xmm3
  mulpd xmm1, xmm2
  mulpd xmm9, xmm3

  addpd xmm4, xmm0
  addpd xmm5, xmm8
  addpd xmm6, xmm1
  addpd xmm7, xmm9

  add rcx, 16
  add rdx, 16
  add r8, 16
  add r9, 16
  dec rax
  jnz @L
{$endif}

@rest:
{$ifdef FPC}
  mov rax, aCount
{$else}
  mov rax, [rbp + $30]
{$endif}
{$ifdef AVX}
  and rax, 3
{$else}
  and rax, 1
{$endif}
  jz @end

@Lrest:
  movsd xmm0, [rcx]      // xmm0 <- pR00[i]
  movsd xmm1, [rdx]      // xmm1 <- pR01[i]
  movsd xmm2, [r8]       // xmm2 <- pR10[i]
  movsd xmm3, [r9]       // xmm3 <- pR11[i]

  movsd xmm8, xmm0
  movsd xmm9, xmm1

  mulsd xmm0, xmm2
  mulsd xmm8, xmm3
  mulsd xmm1, xmm2
  mulsd xmm9, xmm3

  addsd xmm4, xmm0
  addsd xmm5, xmm8
  addsd xmm6, xmm1
  addsd xmm7, xmm9

  add rcx, 8
  add rdx, 8
  add r8, 8
  add r9, 8
  dec rax
  jnz @Lrest

@end:
  movhlps xmm0, xmm4
  movhlps xmm1, xmm5
  movhlps xmm2, xmm6
  movhlps xmm3, xmm7
  addsd xmm0, xmm4
  addsd xmm1, xmm5
  addsd xmm2, xmm6
  addsd xmm3, xmm7
{$ifdef FPC}
  mov rcx, D00
  mov rdx, D01
  mov r8, D10
  mov r9, D11
{$else}
  mov rcx, [rbp + $38]
  mov rdx, [rbp + $40]
  mov r8, [rbp + $48]
  mov r9, [rbp + $50]
{$endif}
  movsd [rcx], xmm0
  movsd [rdx], xmm1
  movsd [r8], xmm2
  movsd [r9], xmm3

  movdqu xmm6, [rsp]
  movdqu xmm7, [rsp + 16]
  movdqu xmm8, [rsp + 32]
  movdqu xmm9, [rsp + 48]
  add rsp, 64
end;
{$else}
var pEnd: PByte;
begin
  if aCount < 0 then
    RaiseNegativeLength;

  D00 := 0;
  D01 := 0;
  D10 := 0;
  D11 := 0;
  pEnd := PByte(pR00) + aCount * SizeOf(Double);
  while PByte(pR00) < pEnd do begin
    D00 := D00 + pR00^ * pR10^;
    D01 := D01 + pR00^ * pR11^;
    D10 := D10 + pR01^ * pR10^;
    D11 := D11 + pR01^ * pR11^;
    Inc(pR00);
    Inc(pR01);
    Inc(pR10);
    Inc(pR11);
  end;
end;
{$endif}

procedure Differences(pX, pRes: PDouble; aCount: NativeInt);
var x0, x1: Double;
    pEnd: PByte;
begin
  pEnd := PByte(pX) + aCount * SizeOf(Double);
  x0 := pX^;
  Inc(pX);
  while PByte(pX) < pEnd do begin
    x1 := pX^;
    pRes^ := x1 - x0;
    x0 := x1;
    Inc(pRes);
    Inc(pX);
  end;
end;

procedure Differences(pX, pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pX, EDX <- pRes, ECX <- aCount
  push ebx
  dec ecx
  mov ebx, ecx
  shr ecx, 2
  jz @rest

@L:
  movups xmm0, [eax]
  movups xmm1, [eax + 4]
  subps xmm1, xmm0
  movups [edx], xmm1
  add eax, 16
  add edx, 16
  dec ecx
  jnz @L

@rest:
  mov ecx, ebx
  and ecx, 3
  jz @end

@Lrest:
  movss xmm0, [eax]
  movss xmm1, [eax + 4]
  subss xmm1, xmm0
  movss [edx], xmm1
  add eax, 4
  add edx, 4
  dec ecx
  jnz @Lrest

@end:
  pop ebx
end;
{$elseif defined(ASMx64)}
asm
  // RCX <- pX, RDX <- pRes, R8 <- aCount
  mov rax, rcx
  dec r8
  mov rcx, r8
  shr rcx, 3
  jz @rest

@L:
{$ifdef AVX}
  vmovups ymm0, [rax]
  vmovups ymm1, [rax + 4]
  vsubps ymm1, ymm1, ymm0
  add rax, 32
  vmovups [rdx], ymm1
  add rdx, 32
{$else}
  movups xmm0, [rax]
  movups xmm1, [rax + 4]
  subps xmm1, xmm0
  add rax, 16
  movups [rdx], xmm1
  add rdx, 16

  movups xmm0, [rax]
  movups xmm1, [rax + 4]
  subps xmm1, xmm0
  add rax, 16
  movups [rdx], xmm1
  add rdx, 16
{$endif}
  dec rcx
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  mov rcx, r8
  and rcx, 7
  jz @end

@Lrest:
  movss xmm0, [rax]
  movss xmm1, [rax + 4]
  subss xmm1, xmm0
  movss [rdx], xmm1
  add rax, 4
  add rdx, 4
  dec rcx
  jnz @Lrest

@end:
end;
{$else}
var pXn: PSingle;
    pEnd: PByte;
begin
  pXn := pX;
  Inc(pXn);
  pEnd := PByte(pX) + aCount * cF32Sz;
  while PByte(pXn) < pEnd do begin
    pRes^ := pXn^ - pX^;
    Inc(pRes);
    pX := pXn;
    Inc(pXn);
  end;
end;
{$endif}

procedure Differences(pX, pRes: PDouble; aXStep, aResStep, aCount: NativeInt);
var pXn: PDouble;
    count: NativeInt;
begin
  count := (aCount - 1) div Abs(aXStep);
  pXn := pX;
  Inc(pXn, aXStep);
  while count > 0 do begin
    pRes^ := pXn^ - pX^;
    Inc(pRes, aResStep);
    pX := pXn;
    Inc(pXn, aXStep);
    Dec(count);
  end;
end;

procedure Differences(pX, pRes: PSingle; aXStep, aResStep, aCount: NativeInt);
{$if defined(ASMx86)}
asm
  // EAX <- pX, EDX <- pRes, ECX <- aXStep, [EBP + 8] <- aCount, [EBP + 12] <- aResStep
  push ebx
  push esi
  push edi
  mov esi, eax // ESI <- pX
  mov edi, edx // EDI <- pRes

  mov eax, [ebp + 8]
  cmp eax, 1
  jle @end
  mov ebx, ecx
  test ebx, ebx
  jns @positiveStep
  neg ebx
@positiveStep:
  dec eax
  xor edx, edx
  div ebx
  mov ebx, eax

  mov eax, ecx // EAX <- aXStep
  mov edx, [ebp + 12] // EDX <- aResStep
  shl eax, 2
  shl edx, 2
  mov ecx, ebx
  shr ecx, 2
  jz @rest

@mainLoop:
  movss xmm0, [esi]
  add esi, eax
  movss xmm2, [esi]
  insertps xmm0, xmm2, 10h
  insertps xmm1, xmm2, 00h
  add esi, eax
  movss xmm2, [esi]
  insertps xmm0, xmm2, 20h
  insertps xmm1, xmm2, 10h
  add esi, eax
  movss xmm2, [esi]
  insertps xmm0, xmm2, 30h
  insertps xmm1, xmm2, 20h
  add esi, eax
  movss xmm2, [esi]
  insertps xmm1, xmm2, 30h

  subps xmm1, xmm0 // xmm1 <- X[i .. i+3] - X[i+1 .. i+4]

  movss [edi], xmm1
  add edi, edx
  extractps [edi], xmm1, 1
  add edi, edx
  extractps [edi], xmm1, 2
  add edi, edx
  extractps [edi], xmm1, 3
  add edi, edx

  dec ecx
  jnz @mainLoop

@rest:
  mov ecx, ebx
  and ecx, 3
  jz @end

@restLoop:
  movss xmm0, [esi]
  add esi, eax
  movss xmm1, [esi]
  subss xmm1, xmm0
  movss [edi], xmm1
  add edi, edx
  dec ecx
  jnz @restLoop

@end:
  pop edi
  pop esi
  pop ebx
end;
{$else}
var pXn: PSingle;
    count: NativeInt;
begin
  count := (aCount - 1) div Abs(aXStep);
  pXn := pX;
  Inc(pXn, aXStep);
  while count > 0 do begin
    pRes^ := pXn^ - pX^;
    Inc(pRes, aResStep);
    pX := pXn;
    Inc(pXn, aXStep);
    Dec(count);
  end;
end;
{$endif}

procedure SQDiffs(pX, pY, pRes: PDouble; aCount: NativeInt);
{$if defined(ASMx64)}
{$ifdef FPC}{$CODEALIGN PROC=16}{$else}{$CODEALIGN 16}{$endif}
// RCX <- pX, RDX <- pY, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 2
  jz @rest
{$ifdef AVX}
@L:
  vmovups ymm0, [rcx]
  vmovups ymm1, [rdx]
  vsubpd ymm0, ymm0, ymm1
  vmulpd ymm0, ymm0, ymm0
  vmovups [r8], ymm0
  add rcx, 32
  add rdx, 32
  add r8, 32
  dec r9
  jnz @L

  vzeroupper
{$else}
@L:
  movupd xmm0, [rcx]
  movupd xmm1, [rdx]
  subpd xmm0, xmm1
  mulpd xmm0, xmm0
  movupd [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  movupd xmm0, [rcx]
  movupd xmm1, [rdx]
  subpd xmm0, xmm1
  mulpd xmm0, xmm0
  movupd [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L
{$endif}
@rest:
  and r10, 3
  jz @end
@Lrest:
  movq xmm0, [rcx]
  movq xmm1, [rdx]
  subsd xmm0, xmm1
  mulsd xmm0, xmm0
  movq [r8], xmm0
  add rcx, 8
  add rdx, 8
  add r8, 8
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    d: Double;
begin
  pEnd := PByte(pX) + aCount * cF64Sz;
  while PByte(pX) < pEnd do begin
    d := pX^ - pY^;
    pRes^ := d * d;
    Inc(pRes);
    Inc(pX);
    Inc(pY);
  end;
end;
{$endif}

procedure SQDiffs(pX, pY, pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pX, RDX <- pY, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 2
  jz @rest
@L:
  movups xmm0, [rcx]
  movups xmm1, [rdx]
  subps xmm0, xmm1
  mulps xmm0, xmm0
  movups [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L
@rest:
  and r10, 3
  jz @end
@Lrest:
  movd xmm0, [rcx]
  movd xmm1, [rdx]
  subss xmm0, xmm1
  mulss xmm0, xmm0
  movd [r8], xmm0
  add rcx, 4
  add rdx, 4
  add r8, 4
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    d: Double;
begin
  pEnd := PByte(pX) + aCount * cF32Sz;
  while PByte(pX) < pEnd do begin
    d := pX^ - pY^;
    pRes^ := d * d;
    Inc(pRes);
    Inc(pX);
    Inc(pY);
  end;
end;
{$endif}

function SquaredEuclideanDistance(pX, pY: PDouble; aCount: NativeInt): Double;
{$if defined(ASMx64)}
// RCX <- pX, RDX <- pY, R8 <- aCount
asm
{$ifdef DEBUG}
  cmp r8, 0
  jg @begin
  call RaiseNotPositiveLength
{$endif}
@begin:
  xorps xmm0, xmm0
  mov r9, r8
  shr r8, 2
  jz @rest
@L:
  movupd xmm1, [rcx]
  movupd xmm2, [rdx]
  subpd xmm1, xmm2
  mulpd xmm1, xmm1
  addpd xmm0, xmm1
  add rcx, 16
  add rdx, 16
  movupd xmm1, [rcx]
  movupd xmm2, [rdx]
  subpd xmm1, xmm2
  mulpd xmm1, xmm1
  addpd xmm0, xmm1
  add rcx, 16
  add rdx, 16
  dec r8
  jnz @L

  // horizontal sum
  movhlps xmm1, xmm0
  addsd xmm0, xmm1
@rest:
  and r9, 3
  jz @end
@Lrest:
  movsd xmm1, [rcx]
  movsd xmm2, [rdx]
  subsd xmm1, xmm2
  mulsd xmm1, xmm1
  addsd xmm0, xmm1
  add rcx, 8
  add rdx, 8
  dec r9
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    d: Double;
begin
  Assert(aCount > 0);
  Result := 0;
  pEnd := PByte(pX) + aCount * cF64Sz;
  while PByte(pX) < pEnd do begin
    d := pX^ - pY^;
    Result := Result + d * d;
    Inc(pX);
    Inc(pY);
  end;
end;
{$endif}

function SquaredEuclideanDistance(pX, pY: PSingle; aCount: NativeInt): Single;
{$if defined(ASMx64)}
// RCX <- pX, RDX <- pY, R8 <- aCount
asm
{$ifdef DEBUG}
  cmp r8, 0
  jg @begin
  call RaiseNotPositiveLength
{$endif}
@begin:
  xorps xmm0, xmm0
  mov r9, r8
  shr r8, 3
  jz @rest
@L:
  movups xmm1, [rcx]
  movups xmm2, [rdx]
  subps xmm1, xmm2
  mulps xmm1, xmm1
  addps xmm0, xmm1
  add rcx, 16
  add rdx, 16
  movups xmm1, [rcx]
  movups xmm2, [rdx]
  subps xmm1, xmm2
  mulps xmm1, xmm1
  addps xmm0, xmm1
  add rcx, 16
  add rdx, 16
  dec r8
  jnz @L

  // horizontal sum
  movhlps xmm1, xmm0
  addps xmm0, xmm1
  movaps xmm1, xmm0
  shufps xmm1, xmm1, 1
  addss xmm0, xmm1
@rest:
  and r9, 7
  jz @end
@Lrest:
  movss xmm1, [rcx]
  movss xmm2, [rdx]
  subss xmm1, xmm2
  mulss xmm1, xmm1
  addss xmm0, xmm1
  add rcx, 4
  add rdx, 4
  dec r9
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    d: Single;
begin
  Assert(aCount > 0);
  Result := 0;
  pEnd := PByte(pX) + aCount * cF32Sz;
  while PByte(pX) < pEnd do begin
    d := pX^ - pY^;
    Result := Result + d * d;
    Inc(pX);
    Inc(pY);
  end;
end;
{$endif}

function NormL1(pX: PDouble; aCount: NativeInt): Double;
{$if defined(ASMx64)}
const cMask: UInt64 = $7FFFFFFFFFFFFFFF;
 // RCX <- pX, RDX <- aCount
 asm
{$ifdef DEBUG}
  cmp rdx, 0
  jg @begin
  call RaiseNotPositiveLength
{$endif}
@begin:
{$ifdef FPC}
  movq xmm2, [rip + cMask]
{$else}
  movq xmm2, cMask
{$endif}
  movlhps xmm2, xmm2
  xorpd xmm0, xmm0
  mov r8, rdx
  shr rdx, 2
  jz @rest
@L:
  movupd xmm1, [rcx]
  andpd xmm1, xmm2
  addpd xmm0, xmm1
  add rcx, 16
  movupd xmm1, [rcx]
  andpd xmm1, xmm2
  addpd xmm0, xmm1
  add rcx, 16
  dec rdx
  jnz @L

  // horizontal sum
  movhlps xmm1, xmm0
  addsd xmm0, xmm1
 @rest:
  and r8, 3
  jz @end
@Lrest:
  movsd xmm1, [rcx]
  andpd xmm1, xmm2
  addsd xmm0, xmm1
  add rcx, 8
  dec r8
  jnz @Lrest
 @end:
 end;
{$else}
var pEnd: PByte;
begin
  Assert(aCount > 0);
  Result := 0;
  pEnd := PByte(pX) + aCount * cF64Sz;
  while PByte(pX) < pEnd do begin
    Result := Result + Abs(pX^);
    Inc(pX);
  end;
end;
{$endif}

function NormL2(pX: PDouble; aCount: NativeInt): Double;
{$if defined(ASMx64)}
// RCX <- pX, RDX <- aCount
asm
{$ifdef DEBUG}
  cmp rdx, 0
  jg @begin
  call RaiseNotPositiveLength
{$endif}
@begin:
  xorpd xmm0, xmm0
  mov r8, rdx
  shr rdx, 2
  jz @rest
@L:
  movupd xmm1, [rcx]
  mulpd xmm1, xmm1
  addpd xmm0, xmm1
  add rcx, 16
  movupd xmm1, [rcx]
  mulpd xmm1, xmm1
  addpd xmm0, xmm1
  add rcx, 16
  dec rdx
  jnz @L

  movhlps xmm1, xmm0
  addsd xmm0, xmm1
@rest:
  and r8, 3
  jz @end
@Lrest:
  movsd xmm1, [rcx]
  mulsd xmm1, xmm1
  addpd xmm0, xmm1
  add rcx, 8
  dec r8
  jnz @Lrest
@end:
  sqrtsd xmm0, xmm0
end;
{$else}
var pEnd: PByte;
begin
  Assert(aCount > 0);
  Result := 0;
  pEnd := PByte(pX) + aCount * cF64Sz;
  while PByte(pX) < pEnd do begin
    Result := Result + Sqr(pX^);
    Inc(pX);
  end;
  Result := Sqrt(Result);
end;
{$endif}

function NormLInf(pX: PDouble; aCount: NativeInt): Double;
{$if defined(ASMx64)}
// RCX <- pX, RDX <- aCount
const cMask: UInt64 = $7FFFFFFFFFFFFFFF;
asm
{$ifdef DEBUG}
  cmp rdx, 0
  jg @begin
  call RaiseNotPositiveLength
{$endif}
@begin:
{$ifdef FPC}
  movq xmm2, [rip + cMask]
{$else}
  movq xmm2, cMask
{$endif}
  movlhps xmm2, xmm2
  xorpd xmm0, xmm0
  mov r8, rdx
  shr rdx, 2
  jz @rest
@L:
  movupd xmm1, [rcx]
  andpd xmm1, xmm2
  maxpd xmm0, xmm1
  add rcx, 16
  movupd xmm1, [rcx]
  andpd xmm1, xmm2
  maxpd xmm0, xmm1
  add rcx, 16
  dec rdx
  jnz @L

  movhlps xmm1, xmm0
  maxsd xmm0, xmm1
@rest:
  and r8, 3
  jz @end
@Lrest:
  movsd xmm1, [rcx]
  andpd xmm1, xmm2
  maxsd xmm0, xmm1
  add rcx, 8
  dec r8
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    v: Single;
begin
  Assert(aCount > 0);
  Result := 0;
  pEnd := PByte(pX) + aCount * cF64Sz;
  while PByte(pX) < pEnd do begin
    v := Abs(pX^);
    if v > Result then
      Result := v;
    Inc(pX);
  end;
end;
{$endif}

function Norm(pX: PDouble; aCount: NativeInt; p: Double = 2): Double;
var pEnd: PByte;
begin
  Assert((aCount > 0) and (p >= 1));

  if p = 1 then
    Result := NormL1(pX, aCount)
  else
  if p = 2 then
    Result := NormL2(pX, aCount)
  else
  if p = Infinity then
    Result := NormLInf(pX, aCount)
  else begin
    pEnd := PByte(pX) + aCount * cF64Sz;
    Result := 0;
    while PByte(pX) < pEnd do begin
      Result := Result + Power(Abs(pX^), p);
      Inc(pX);
    end;
    Result := Power(Result, 1/p);
  end;
end;

function Norm(const X: TArray<Double>; p: Double = 2): Double;
begin
  Result := Norm(PDouble(X), Length(X), p);
end;

function NormL1(pX: PSingle; aCount: NativeInt): Single;
{$if defined(ASMx64)}
const cMask: UInt64 = $7FFFFFFF7FFFFFFF;
 // RCX <- pX, RDX <- aCount
 asm
{$ifdef DEBUG}
  cmp rdx, 0
  jg @begin
  call RaiseNotPositiveLength
{$endif}
@begin:
{$ifdef FPC}
  movq xmm2, [rip + cMask]
{$else}
  movq xmm2, cMask
{$endif}
  movlhps xmm2, xmm2
  xorps xmm0, xmm0
  mov r8, rdx
  shr rdx, 3
  jz @rest
@L:
  movups xmm1, [rcx]
  andps xmm1, xmm2
  addps xmm0, xmm1
  add rcx, 16
  movups xmm1, [rcx]
  andps xmm1, xmm2
  addps xmm0, xmm1
  add rcx, 16
  dec rdx
  jnz @L

  // horizontal sum
  movhlps xmm1, xmm0
  addps xmm0, xmm1
  movaps xmm1, xmm0
  shufps xmm1, xmm1, 1
  addss xmm0, xmm1
 @rest:
  and r8, 7
  jz @end
@Lrest:
  movss xmm1, [rcx]
  andps xmm1, xmm2
  addss xmm0, xmm1
  add rcx, 4
  dec r8
  jnz @Lrest
 @end:
 end;
{$else}
var pEnd: PByte;
begin
  Assert(aCount > 0);
  Result := 0;
  pEnd := PByte(pX) + aCount * cF32Sz;
  while PByte(pX) < pEnd do begin
    Result := Result + Abs(pX^);
    Inc(pX);
  end;
end;
{$endif}

function NormL2(pX: PSingle; aCount: NativeInt): Single;
{$if defined(ASMx64)}
// RCX <- pX, RDX <- aCount
asm
{$ifdef DEBUG}
  cmp rdx, 0
  jg @begin
  call RaiseNotPositiveLength
{$endif}
@begin:
  xorps xmm0, xmm0
  mov r8, rdx
  shr rdx, 3
  jz @rest
@L:
  movups xmm1, [rcx]
  mulps xmm1, xmm1
  addps xmm0, xmm1
  add rcx, 16
  movups xmm1, [rcx]
  mulps xmm1, xmm1
  addps xmm0, xmm1
  add rcx, 16
  dec rdx
  jnz @L

  movhlps xmm1, xmm0
  addps xmm0, xmm1
  movaps xmm1, xmm0
  shufps xmm1, xmm1, 1
  addss xmm0, xmm1
@rest:
  and r8, 7
  jz @end
@Lrest:
  movss xmm1, [rcx]
  mulss xmm1, xmm1
  addps xmm0, xmm1
  add rcx, 4
  dec r8
  jnz @Lrest
@end:
  sqrtss xmm0, xmm0
end;
{$else}
var pEnd: PByte;
begin
  Assert(aCount > 0);
  Result := 0;
  pEnd := PByte(pX) + aCount * cF32Sz;
  while PByte(pX) < pEnd do begin
    Result := Result + Sqr(pX^);
    Inc(pX);
  end;
  Result := Sqrt(Result);
end;
{$endif}

function NormLInf(pX: PSingle; aCount: NativeInt): Single;
{$if defined(ASMx64)}
// RCX <- pX, RDX <- aCount
const cMask: UInt64 = $7FFFFFFF7FFFFFFF;
asm
{$ifdef DEBUG}
  cmp rdx, 0
  jg @begin
  call RaiseNotPositiveLength
{$endif}
@begin:
{$ifdef FPC}
  movq xmm2, [rip + cMask]
{$else}
  movq xmm2, cMask
{$endif}
  movlhps xmm2, xmm2
  xorps xmm0, xmm0
  mov r8, rdx
  shr rdx, 3
  jz @rest
@L:
  movups xmm1, [rcx]
  andps xmm1, xmm2
  maxps xmm0, xmm1
  add rcx, 16
  movups xmm1, [rcx]
  andps xmm1, xmm2
  maxps xmm0, xmm1
  add rcx, 16
  dec rdx
  jnz @L

  movhlps xmm1, xmm0
  maxps xmm0, xmm1
  movaps xmm1, xmm0
  shufps xmm1, xmm1, 1
  maxss xmm0, xmm1
@rest:
  and r8, 7
  jz @end
@Lrest:
  movss xmm1, [rcx]
  andps xmm1, xmm2
  maxss xmm0, xmm1
  add rcx, 4
  dec r8
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    v: Single;
begin
  Assert(aCount > 0);
  Result := 0;
  pEnd := PByte(pX) + aCount * cF32Sz;
  while PByte(pX) < pEnd do begin
    v := Abs(pX^);
    if v > Result then
      Result := v;
    Inc(pX);
  end;
end;
{$endif}

function Norm(pX: PSingle; aCount: NativeInt; p: Single = 2): Single;
var pEnd: PByte;
begin
  Assert((aCount > 0) and (p >= 1));

  if p = 1 then
    Result := NormL1(pX, aCount)
  else
  if p = 2 then
    Result := NormL2(pX, aCount)
  else
  if p = Infinity then
    Result := NormLInf(pX, aCount)
  else begin
    pEnd := PByte(pX) + aCount * cF32Sz;
    Result := 0;
    while PByte(pX) < pEnd do begin
      Result := Result + Power(Abs(pX^), p);
      Inc(pX);
    end;
    Result := Power(Result, 1/p);
  end;
end;

function Norm(const X: TArray<Single>; p: Single = 2): Single;
begin
  Result := Norm(PSingle(X), Length(X), p);
end;

{$ifdef RANGEON}
   {$R-}
{$endif}

{$ifdef OVERFLOWON}
  {$Q-}
{$endif}

function SatAdd_U8(a, b: UInt8): UInt8;
begin
  Result := a + b;
  Result := (Result or (-Int8(Result < a)));
end;

function SatSub_U8(a, b: UInt8): UInt8;
begin
  Result := a - b;
  Result := (Result and (-Int8(Result <= a)));
end;

function Min_2U8(a, b: UInt8): UInt8;
{$if defined(zzASMx64)}
asm
  // RCX <- a, RDX <- b
  mov al, dl // AL <- b
  sub al, cl // AL <- b - a
  setnc cl
  neg cl     // CL <- -(AL <= b)
  and al, cl
  sub dl, al
  mov al, dl
end;
//asm
//  movzx   eax, cl       // zero-extend a
//  movzx   edx, dl       // zero-extend b
//  cmp     eax, edx      // unsigned compare
//  cmova   eax, edx      // if a > b, eax := b
//end;
{$else}
begin
  // Result := b - Max(b - a, 0)
  Result := b - a;
  Result := Result and (-Int8(Result <= b)); // Result <- Max(b - a, 0)
  Result := b - Result;
end;
{$endif}

function Min_3U8(a, b, c: UInt8): UInt8;
begin
  Result := b - a;
  Result := Result and (-Int8(Result <= b));
  Result := b - Result;
  Result := c - Result;
  Result := Result and (-Int8(Result <= c));
  Result := c - Result;
end;

function Min_4U8(a, b, c, d: UInt8): UInt8;
begin
  Result := b - a;
  Result := Result and (-Int8(Result <= b));
  Result := b - Result;
  Result := c - Result;
  Result := Result and (-Int8(Result <= c));
  Result := c - Result;
  Result := d - Result;
  Result := Result and (-Int8(Result <= d));
  Result := d - Result;
end;

function Min_NU8(pA: PUInt8; N: NativeInt): UInt8;
{$if defined(ASMx64)}
asm
  // RCX <- pA, RDX <- N, Return in AL.
  test    rdx, rdx
  jnz     @init
  xor     eax, eax            // N=0 -> return 0
  jmp     @end

@init:
  mov     r8, rcx             // r8 := ptr
  pcmpeqb xmm0, xmm0          // xmm0 := 0xFF in all lanes (start max for unsigned)

@L:
  cmp     rdx, 16
  jb      @reduce

  movdqu  xmm1, [r8]          // load 16 bytes (unaligned ok)
  pminub  xmm0, xmm1          // running per-byte min
  add     r8, 16
  sub     rdx, 16
  jmp     @L

@reduce:
  // Horizontal reduce xmm0 (16 lanes) -> 1 byte in AL
  movdqa  xmm1, xmm0
  psrldq  xmm1, 8
  pminub  xmm0, xmm1
  movdqa  xmm1, xmm0
  psrldq  xmm1, 4
  pminub  xmm0, xmm1
  movdqa  xmm1, xmm0
  psrldq  xmm1, 2
  pminub  xmm0, xmm1
  movdqa  xmm1, xmm0
  psrldq  xmm1, 1
  pminub  xmm0, xmm1

  movd    eax, xmm0           // AL now holds min so far (or 0xFF if no blocks)

  // Tail: rdx = remaining (<16). Compare scalarly (unsigned).
  test    rdx, rdx
  jz      @end

@rest:
  movzx   r9d, byte ptr [r8]  // load next byte to r9d
  cmp     eax, r9d
  cmova   eax, r9d            // if AL > byte, AL := byte (unsigned)
  inc     r8
  dec     rdx
  jnz     @rest

@end:
end;
{$else}
begin
  Result := pA^;
  while N > 1 do begin
    Inc(pA);
    if pA^ < Result then
      Result := pA^;
    Dec(N);
  end;
end;
{$endif}

function Max_2U8(a, b: UInt8): UInt8;
begin
  Result := a - b;
  Result := Result and (-Int8(Result <= a)); // Result <- Max(a - b, 0);
  Result := b + Result;
end;

function Max_NU8(pA: PUInt8; N: NativeInt): UInt8;
{$if defined(ASMx64)}
asm
  // RCX <- pA, RDX <- N, Return in AL.
  test    rdx, rdx
  jnz     @init
  xor     eax, eax            // N=0 -> return 0
  jmp     @end

@init:
  mov     r8, rcx             // r8 := ptr
  xorps xmm0, xmm0          // xmm0 := 0x00 in all lanes (start min for unsigned)

@L:
  cmp     rdx, 16
  jb      @reduce

  movdqu  xmm1, [r8]          // load 16 bytes (unaligned ok)
  pmaxub  xmm0, xmm1          // running per-byte max
  add     r8, 16
  sub     rdx, 16
  jmp     @L

@reduce:
  // Horizontal reduce xmm0 (16 lanes) -> 1 byte in AL
  movdqa  xmm1, xmm0
  psrldq  xmm1, 8
  pmaxub  xmm0, xmm1
  movdqa  xmm1, xmm0
  psrldq  xmm1, 4
  pmaxub  xmm0, xmm1
  movdqa  xmm1, xmm0
  psrldq  xmm1, 2
  pmaxub  xmm0, xmm1
  movdqa  xmm1, xmm0
  psrldq  xmm1, 1
  pmaxub  xmm0, xmm1

  movd    eax, xmm0           // AL now holds min so far (or 0xFF if no blocks)

  // Tail: rdx = remaining (<16). Compare scalarly (unsigned).
  test    rdx, rdx
  jz      @end

@rest:
  movzx   r9d, byte ptr [r8]  // load next byte to r9d
  cmp     r9d, eax
  cmova   eax, r9d            // if AL > byte, AL := byte (unsigned)
  inc     r8
  dec     rdx
  jnz     @rest

@end:
end;
{$else}
begin
  Result := pA^;
  while N > 1 do begin
    Inc(pA);
    if pA^ > Result then
      Result := pA^;
    Dec(N);
  end;
end;
{$endif}

procedure VecMin(pA, pB, pRes: PUInt8; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 5
  jz @rest
@L:
{$ifdef AVX}
  vmovdqu ymm0, [rcx]
  vpminub ymm0, ymm0, [rdx]
  vmovdqu [r8], ymm0
  add rcx, 32
  add rdx, 32
  add r8, 32
{$else}
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  pminub xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16

  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  pminub xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
{$endif}
  dec r9
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r10, 31
  jz @end
@Lrest:
  movzx eax, byte ptr [rcx]
  movzx r11d, byte ptr [rdx]
  cmp eax, r11d
  cmova eax, r11d
  mov byte ptr [r8], al
  inc rcx
  inc rdx
  inc r8
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount;
  while PByte(pA) < pEnd do begin
    if pA^ < pB^ then
      pRes^ := pA^
    else
      pRes^ := pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMin(pA, pB, pRes: PDouble; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pRes, r9 <- aCount
asm
  mov r10, r9
  shr r9, 2
  jz @rest
@L:
{$ifdef AVX}
  vmovupd ymm0, [rcx]
  vmovupd ymm1, [rdx]
  vminpd ymm0, ymm0, ymm1
  vmovupd [r8], ymm0
  add rcx, 32
  add rdx, 32
  add r8, 32
{$else}
  movupd xmm0, [rcx]
  movupd xmm1, [rdx]
  minpd xmm0, xmm1
  movupd [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16

  movupd xmm0, [rcx]
  movupd xmm1, [rdx]
  minpd xmm0, xmm1
  movupd [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
{$endif}
  dec r9
  jnz @L

@rest:
  and r10, 3
  jz @end
@Lrest:
  movsd xmm0, [rcx]
  movsd xmm1, [rdx]
  minsd xmm0, xmm1
  movsd [r8], xmm0
  add rcx, 8
  add rdx, 8
  add r8, 8
  dec r10
  jnz @Lrest

@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF64Sz;
  while PByte(pA) < pEnd do begin
    if pA^ < pB^ then
      pRes^ := pA^
    else
      pRes^ := pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMax(pA, pB, pRes: PUInt8; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 5
  jz @rest
@L:
{$ifdef AVX}
  vmovdqu ymm0, [rcx]
  vpmaxub ymm0, ymm0, [rdx]
  vmovdqu [r8], ymm0
  add rcx, 32
  add rdx, 32
  add r8, 32
{$else}
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  pmaxub xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16

  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  pmaxub xmm0, xmm1
  movdqu [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
{$endif}
  dec r9
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r10, 31
  jz @end
@Lrest:
  movzx eax, byte ptr [rcx]
  movzx r11d, byte ptr [rdx]
  cmp r11d, eax
  cmova eax, r11d
  mov byte ptr [r8], al
  inc rcx
  inc rdx
  inc r8
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount;
  while PByte(pA) < pEnd do begin
    if pA^ > pB^ then
      pRes^ := pA^
    else
      pRes^ := pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMax(pA, pB, pRes: PDouble; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pRes, r9 <- aCount
asm
  mov r10, r9
  shr r9, 2
  jz @rest
@L:
{$ifdef AVX}
  vmovupd ymm0, [rcx]
  vmovupd ymm1, [rdx]
  vmaxpd ymm0, ymm0, ymm1
  vmovupd [r8], ymm0
  add rcx, 32
  add rdx, 32
  add r8, 32
{$else}
  movupd xmm0, [rcx]
  movupd xmm1, [rdx]
  maxpd xmm0, xmm1
  movupd [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16

  movupd xmm0, [rcx]
  movupd xmm1, [rdx]
  maxpd xmm0, xmm1
  movupd [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
{$endif}
  dec r9
  jnz @L

@rest:
  and r10, 3
  jz @end
@Lrest:
  movsd xmm0, [rcx]
  movsd xmm1, [rdx]
  maxsd xmm0, xmm1
  movsd [r8], xmm0
  add rcx, 8
  add rdx, 8
  add r8, 8
  dec r10
  jnz @Lrest

@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF64Sz;
  while PByte(pA) < pEnd do begin
    if pA^ > pB^ then
      pRes^ := pA^
    else
      pRes^ := pB^;
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMax(A: Single; pB, pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx64)}
// XMM0 <- A, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 3
  jz @rest
{$ifdef AVX}
  vbroadcastss ymm0, xmm0
{$else}
  movss xmm1, xmm0
  shufps xmm0, xmm1, 0  //xmm1 <- 4 x B
{$endif}
@L:
{$ifdef AVX}
  vmovups ymm1, [rdx]
  vmaxps ymm1, ymm1, ymm0
  vmovups [r8], ymm1
  add rdx, 32
  add r8, 32
{$else}
  movups xmm1, [rdx]
  maxps xmm1, xmm0
  movups [r8], xmm1
  add rdx, 16
  add r8, 16

  movups xmm1, [rdx]
  maxps xmm1, xmm0
  movups [r8], xmm1
  add rdx, 16
  add r8, 16
{$endif}
  dec r9
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r10, 7
  jz @end
@Lrest:
  movss xmm1, [rdx]
  maxss xmm1, xmm0
  movss [r8], xmm1
  add rdx, 4
  add r8, 4
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pB) + aCount * cF32Sz;
  while PByte(pB) < pEnd do begin
    pRes^ := Max(A, pB^);
    Inc(pRes);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMax(pA, pB, pRes: PSingle; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pRes, R9 <- aCount
asm
  mov r10, r9
  shr r9, 3
  jz @rest
@L:
  movups xmm0, [rcx]
  movups xmm1, [rdx]
  maxps xmm0, xmm1
  movups [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  movups xmm0, [rcx]
  movups xmm1, [rdx]
  maxps xmm0, xmm1
  movups [r8], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  dec r9
  jnz @L
@rest:
  and r10, 7
  jz @end
@Lrest:
  movss xmm0, [rcx]
  movss xmm1, [rdx]
  maxss xmm0, xmm1
  movss [r8], xmm0
  add rcx, 4
  add rdx, 4
  add r8, 4
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(pA) + aCount * cF32Sz;
  while PByte(pA) < pEnd do begin
    pRes^ := Max(pA^, pB^);
    Inc(pRes);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMinMax(pA, pB, pMin, pMax: PUInt8; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pMin, R9 <- pMax, [RBP + $30] <- aCount
asm
{$ifdef FPC}
  mov r10, aCount
{$else}
  mov r10, [rbp + $30]
{$endif}
  shr r10, 5
  jz @rest16
@L:
{$ifdef AVX}
  vmovdqu ymm0, [rcx]
  vmovdqu ymm1, [rdx]
  vpminub ymm2, ymm1, ymm0
  vmovdqu [r8], ymm2
  vpmaxub ymm2, ymm1, ymm0
  vmovdqu [r9], ymm2
  add rcx, 32
  add rdx, 32
  add r8, 32
  add r9, 32
{$else}
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  movaps xmm2, xmm0
  pminub xmm2, xmm1
  movdqu [r8], xmm2
  pmaxub xmm0, xmm1
  movdqu [r9], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  add r9, 16

  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  movaps xmm2, xmm0
  pminub xmm2, xmm1
  movdqu [r8], xmm2
  pmaxub xmm0, xmm1
  movdqu [r9], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  add r9, 16
{$endif}
  dec r10
  jnz @L

{$ifdef AVX}
  vzeroupper
{$endif}
@rest16:
{$ifdef FPC}
  mov r10, aCount
{$else}
  mov r10, [rbp + $30]
{$endif}
  and r10, $10
  jz @rest
  movdqu xmm0, [rcx]
  movdqu xmm1, [rdx]
  movaps xmm2, xmm0
  pminub xmm2, xmm1
  movdqu [r8], xmm2
  pmaxub xmm0, xmm1
  movdqu [r9], xmm0
  add rcx, 16
  add rdx, 16
  add r8, 16
  add r9, 16
@rest:
{$ifdef FPC}
  mov r10, aCount
{$else}
  mov r10, [rbp + $30]
{$endif}
  and r10, 15
  jz @end

  push rbx
@Lrest:
  movzx eax, byte ptr [rcx]
  movzx r11d, byte ptr [rdx]
  mov ebx, eax
  cmp eax, r11d
  cmova eax, r11d
  cmovb ebx, r11d
  mov byte ptr [r8], al
  mov byte ptr [r9], bl
  inc rcx
  inc rdx
  inc r8
  inc r9
  dec r10
  jnz @Lrest

  pop rbx
@end:
end;
{$else}
var pEnd: PByte;
    a, b: UInt8;
begin
  pEnd := PByte(pA) + aCount;
  while PByte(pA) < pEnd do begin
    a := pA^;
    b := pB^;
    if a < b then begin
      pMin^ := a;
      pMax^ := b;
    end else begin
      pMin^ := b;
      pMax^ := a;
    end;
    Inc(pMin);
    Inc(pMax);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecMinMax(pA, pB, pMin, pMax: PUInt16; aCount: NativeInt);
{$if defined(zzASMx64)}
// RCX <- pA, RDX <- pB, R8 <- pMin, R9 <- pMax, [RBP + $30] <- aCount
asm
{$ifdef FPC}
  mov r10, aCount
{$else}
  mov r10, [rbp + $30]
{$endif}
  shr r10, 3
  jz @rest
@L:

  dec r10
  jnz @L
@rest:
{$ifdef FPC}
  mov r10, aCount
{$else}
  mov r10, [rbp + $30]
{$endif}
  and r10, 7
  jz @end
@Lrest:
  dec r10
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    a, b: UInt16;
begin
  pEnd := PByte(pA) + aCount * SizeOf(UInt16);
  while PByte(pA) < pEnd do begin
    a := pA^;
    b := pB^;
    if a < b then begin
      pMin^ := a;
      pMax^ := b;
    end else begin
      pMin^ := b;
      pMax^ := a;
    end;
    Inc(pMin);
    Inc(pMax);
    Inc(pA);
    Inc(pB);
  end;
end;
{$endif}

procedure VecClip(pX: PSingle; aCount: NativeInt; const aMin, aMax: Single);
{$if defined(ASMx64)}
// RCX <- pX, RDX <- aCount, XMM2 <- aMin, XMM3 <- aMax
asm
  mov r8, rdx
  shr rdx, 3
  jz @rest
{$ifdef AVX}
  vbroadcastss ymm2, xmm2
  vbroadcastss ymm3, xmm3
{$else}
  movss xmm0, xmm2
  shufps xmm2, xmm0, 0 // xmm2 <- 4 x aMin
  movss xmm0, xmm3
  shufps xmm3, xmm0, 0 // xmm3 <- 4 x aMax
{$endif}
@L:
{$ifdef AVX}
  vmovups ymm0, [rcx]
  vmaxps ymm0, ymm0, ymm2
  vminps ymm0, ymm0, ymm3
  vmovups [rcx], ymm0
  add rcx, 32
{$else}
  movups xmm0, [rcx]
  maxps xmm0, xmm2
  minps xmm0, xmm3
  movups [rcx], xmm0
  add rcx, 16
  movups xmm0, [rcx]
  maxps xmm0, xmm2
  minps xmm0, xmm3
  movups [rcx], xmm0
  add rcx, 16
{$endif}
  dec rdx
  jnz @L
{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r8, 7
  jz @end
@Lrest:
  movss xmm0, [rcx]
  maxss xmm0, xmm2
  minss xmm0, xmm3
  movss [rcx], xmm0
  add rcx, 4
  dec r8
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    v: Single;
begin
  Assert(aMin <= aMax);
  pEnd := PByte(pX) + aCount * cF32Sz;
  while PByte(pX) < pEnd do begin
    v := pX^;
    if v < aMin then
      pX^ := aMin
    else
    if v > aMax then
      pX^ := aMax;
    Inc(pX);
  end;
end;
{$endif}

{$ifdef RANGEON}
  {$R+}
{$endif}

{$ifdef OVERFLOWON}
  {$Q+}
{$endif}

end.
