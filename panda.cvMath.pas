unit panda.cvMath;

interface

uses
    Math
  , panda.Nums
  ;

//{$define NoASM}

{$I AsmDefs.inc}

procedure cvRange(aData: PInteger; aCount: NativeInt; aLo, aStep: Integer); overload;
procedure cvRange(aData: PInt64; aCount: NativeInt; aLo, aStep: Int64); overload;
procedure cvRange(aData: PSingle; aCount: NativeInt; aLo, aStep: Single); overload;
procedure cvRange(aData: PDouble; aCount: NativeInt; aLo, aStep: Double); overload;

procedure cvSqrt(aData: PSingle; aCount: NativeInt); overload;
procedure cvSqrt(aData: PDouble; aCount: NativeInt); overload;

procedure cvExp(aData: PSingle; aCount: NativeInt); overload;
procedure cvExp(aData: PDouble; aCount: NativeInt); overload;

function cvTotal(aData: PInteger; aCount: NativeInt): Integer; overload;
function cvTotal(aData: PSingle; aCount: NativeInt): Single; overload;
function cvTotal(aData: PDouble; aCount: NativeInt): Double; overload;

procedure cvAccum(aData, aRes: PInteger; aCount: NativeInt); overload;
procedure cvAccum(aData, aRes: PSingle; aCount: NativeInt); overload;
procedure cvAccum(aData, aRes: PDouble; aCount: NativeInt); overload;

procedure svAccum(aData: PSingle; aDataStep: NativeInt; aRes: PSingle; aResStep: NativeInt; aCount: NativeInt); overload;

procedure cvMinMax(pData: PSingle; aCount: NativeInt; var aMin, aMax: Single); overload;
procedure cvMinMax(pData: PDouble; aCount: NativeInt; var aMin, aMax: Double); overload;

procedure cvMaxPos(pData: PSingle; aCount: NativeInt; var aPos: NativeInt); overload;

procedure cvAbsMax(pData: PSingle; aCount: NativeInt; var aMax: Single); overload;
procedure cvAbsMax(pData: PDouble; aCount: NativeInt; var aMax: Double); overload;

implementation

{$EXCESSPRECISION OFF} // to prevent Single -> Double conversion by x64 compiler

uses
    panda.cvArithmetic
  ;

{$region 'cvRange'}

procedure cvRange(aData: PInteger; aCount: NativeInt; aLo, aStep: Integer);
var pEnd: PByte;
begin
  pEnd := PByte(aData) + aCount * SizeOf(Integer);
  while PByte(aData) < pEnd do begin
    aData^ := aLo;
    Inc(aLo, aStep);
    Inc(aData);
  end;
end;

procedure cvRange(aData: PInt64; aCount: NativeInt; aLo, aStep: Int64);
var pEnd: PByte;
begin
  pEnd := PByte(aData) + aCount * SizeOf(Int64);
  while PByte(aData) < pEnd do begin
    aData^ := aLo;
    Inc(aLo, aStep);
    Inc(aData);
  end;
end;

procedure cvRange(aData: PSingle; aCount: NativeInt; aLo, aStep: Single);
var pEnd: PByte;
begin
  pEnd := PByte(aData) + aCount * SizeOf(Single);
  while PByte(aData) < pEnd do begin
    aData^ := aLo;
    aLo := aLo + aStep;
    Inc(aData);
  end;
end;

procedure cvRange(aData: PDouble; aCount: NativeInt; aLo, aStep: Double);
var pEnd: PByte;
begin
  pEnd := PByte(aData) + aCount * SizeOf(Double);
  while PByte(aData) < pEnd do begin
    aData^ := aLo;
    aLo := aLo + aStep;
    Inc(aData);
  end;
end;

{$endregion}

{$region 'cvExp'}

procedure cvSqrt(aData: PSingle; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- aData, RDX <- aCount
asm
  mov r8, rdx
  shr rdx, 3
  jz @rest
@L:
  movups xmm0, [rcx]
  sqrtps xmm0, xmm0
  movups [rcx], xmm0
  add rcx, 16
  movups xmm0, [rcx]
  sqrtps xmm0, xmm0
  movups [rcx], xmm0
  add rcx, 16
  dec rdx
  jnz @L
@rest:
  and r8, 7
  jz @end
@Lrest:
  movss xmm0, [rcx]
  sqrtss xmm0, xmm0
  movss [rcx], xmm0
  add rcx, 4
  dec r8
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(aData) + aCount * cF32Sz;
  while PByte(aData) < pEnd do begin
    aData^ := Sqrt(aData^);
    Inc(aData);
  end;
end;
{$endif}

procedure cvSqrt(aData: PDouble; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- aData, RDX <- aCount
asm
  mov r8, rdx
  shr rdx, 2
  jz @rest
@L:
  movupd xmm0, [rcx]
  sqrtpd xmm0, xmm0
  movupd [rcx], xmm0
  add rcx, 16
  movupd xmm0, [rcx]
  sqrtpd xmm0, xmm0
  movupd [rcx], xmm0
  add rcx, 16
  dec rdx
  jnz @L
@rest:
  and r8, 3
  jz @end
@Lrest:
  movsd xmm0, [rcx]
  sqrtsd xmm0, xmm0
  movsd [rcx], xmm0
  add rcx, 8
  dec r8
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
begin
  pEnd := PByte(aData) + aCount * cF32Sz;
  while PByte(aData) < pEnd do begin
    aData^ := Sqrt(aData^);
    Inc(aData);
  end;
end;
{$endif}

procedure cvExp(aData: PSingle; aCount: NativeInt);
var pEnd: PByte;
begin
  pEnd := PByte(aData) + aCount * SizeOf(Single);
  while PByte(aData) < pEnd do begin
    aData^ := System.Exp(aData^);
    Inc(aData);
  end;
end;

procedure cvExp(aData: PDouble; aCount: NativeInt);
var pEnd: PByte;
begin
  pEnd := PByte(aData) + aCount * SizeOf(Double);
  while PByte(aData) < pEnd do begin
    aData^ := System.Exp(aData^);
    Inc(aData);
  end;
end;

{$endregion}

{$region 'cvTotal'}

function cvTotal(aData: PInteger; aCount: NativeInt): Integer;
{$if defined(ASMx64)}
// RCX <- aData, RDX <- aCount, RAX <- result
asm
  xorps xmm0, xmm0
  mov r8, rdx
  shr rdx, 3
  jz @rest
@L:
  movupd xmm1, [rcx]
  paddd xmm0, xmm1
  add rcx, 16
  movupd xmm1, [rcx]
  paddd xmm0, xmm1
  add rcx, 16
  dec rdx
  jnz @L

  // Horizontal sum of xmm0
  movhlps xmm1, xmm0
  paddd xmm0, xmm1
  movaps xmm1, xmm0
  shufps xmm1, xmm1, 1
  paddd xmm0, xmm1

@rest:
  and r8, 7
  jz @end
@Lrest:
  movss xmm1, [rcx]
  paddd xmm0, xmm1
  add rcx, 4
  dec r8
  jnz @Lrest

@end:
  movd eax, xmm0
end;
{$else}
var pEnd: PByte;
begin
  Result := 0;
  pEnd := PByte(aData) + aCount * SizeOf(Integer);
  while PByte(aData) < pEnd do begin
    Inc(Result, aData^);
    Inc(aData);
  end;
end;
{$endif}

function cvTotal(aData: PSingle; aCount: NativeInt): Single;
{$if defined(ASMx64)}
// RCX <- aData, RDX <- aCount, xmm0 <- result
asm
  xorps xmm0, xmm0
  mov r8, rdx
  shr rdx, 3
  jz @rest
@L:
  movups xmm1, [rcx]
  addps xmm0, xmm1
  add rcx, 16
  movups xmm1, [rcx]
  addps xmm0, xmm1
  add rcx, 16
  dec rdx
  jnz @L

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
  movss xmm1, [rcx]
  addss xmm0, xmm1
  add rcx, 4
  dec r8
  jnz @Lrest

@end:
end;
{$else}
var pEnd: PByte;
    res: Double;
begin
  res := 0;
  pEnd := PByte(aData) + aCount * SizeOf(Single);
  while PByte(aData) < pEnd do begin
    res := res + aData^;
    Inc(aData);
  end;
  Result := res;
end;
{$endif}

function cvTotal(aData: PDouble; aCount: NativeInt): Double;
{$if defined(ASMx64)}
// RCX <- aData, RDX <- aCount, xmm0 <- result
asm
  xorps xmm0, xmm0
  mov r8, rdx
  shr rdx, 2
  jz @rest
@L:
  movups xmm1, [rcx]
  addpd xmm0, xmm1
  add rcx, 16
  movups xmm1, [rcx]
  addpd xmm0, xmm1
  add rcx, 16
  dec rdx
  jnz @L

  // Horizontal sum of xmm0
  movhlps xmm1, xmm0
  addsd xmm0, xmm1

@rest:
  and r8, 3
  jz @end
@Lrest:
  movsd xmm1, [rcx]
  addsd xmm0, xmm1
  add rcx, 8
  dec r8
  jnz @Lrest

@end:
end;
{$else}
var pEnd: PByte;
begin
  Result := 0;
  pEnd := PByte(aData) + aCount * SizeOf(Double);
  while PByte(aData) < pEnd do begin
    Result := Result + aData^;
    Inc(aData);
  end;
end;
{$endif}

{$endregion}

{$region 'cvAccum'}

procedure cvAccum(aData, aRes: PInteger; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- aData, RDX <- aRes, R8 <- aCount;
asm
  pxor xmm0, xmm0
  mov r9, r8
  shr r8, 3
  jz @rest
@L:
{$ifdef AVX}
  vmovdqu ymm1, [rcx]
  vpslldq ymm2, ymm1, 4
  vpaddd ymm1, ymm1, ymm2
  vpslldq ymm2, ymm1, 8
  vpaddd ymm1, ymm1, ymm2
  vextracti128 xmm2, ymm1, 1
  vpaddd xmm0, xmm0, xmm1
  movdqu [rdx], xmm0
  vpshufd xmm0, xmm0, $FF
  vpaddd xmm0, xmm0, xmm2
  movdqu [rdx + 16], xmm0
  vpshufd xmm0, xmm0, $FF
  add rcx, 32
  add rdx, 32
{$else}
  movdqu xmm1, [rcx]
  movdqa xmm2, xmm1
  pslldq xmm2, 4
  paddd xmm1, xmm2
  movdqa xmm2, xmm1
  pslldq xmm2, 8
  paddd xmm1, xmm2
  paddd xmm0, xmm1
  movdqu [rdx], xmm0
  pshufd xmm0, xmm0, $FF  //xmm0 <- 4 x s[4*I - 1]
  add rcx, 16
  add rdx, 16

  movdqu xmm1, [rcx]
  movdqa xmm2, xmm1
  pslldq xmm2, 4
  paddd xmm1, xmm2
  movdqa xmm2, xmm1
  pslldq xmm2, 8
  paddd xmm1, xmm2
  paddd xmm0, xmm1
  movdqu [rdx], xmm0
  pshufd xmm0, xmm0, $FF // xmm0 <- 4 x s[8*I - 1]
  add rcx, 16
  add rdx, 16
{$endif}
  dec r8
  jnz @L
{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r9, 7
  jz @end
  movd eax, xmm0
@Lrest:
  add eax, [rcx]
  mov [rdx], eax
  add rcx, 4
  add rdx, 4
  dec r9
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    s: Integer;
begin
  pEnd := PByte(aData) + aCount * cI32Sz;
  s := 0;
  while PByte(aData) < pEnd do begin
    Inc(s, aData^);
    aRes^ := s;
    Inc(aData);
    Inc(aRes);
  end;
end;
{$endif}

procedure cvAccum(aData, aRes: PSingle; aCount: NativeInt);
{$if defined(ASMx64)}
// RCX <- aData, RDX <- aRes, R8 <- aCount;
asm
  pxor xmm0, xmm0
  mov r9, r8
  shr r8, 3
  jz @rest
@L:
{$ifdef AVX}
  vmovups ymm1, [rcx]
  vpslldq ymm2, ymm1, 4
  vaddps ymm1, ymm1, ymm2
  vpslldq ymm2, ymm1, 8
  vaddps ymm1, ymm1, ymm2
  vextracti128 xmm2, ymm1, 1
  vaddps xmm0, xmm0, xmm1
  movups [rdx], xmm0
  vpshufd xmm0, xmm0, $FF
  vaddps xmm0, xmm0, xmm2
  movups [rdx + 16], xmm0
  vpshufd xmm0, xmm0, $FF
  add rcx, 32
  add rdx, 32
{$else}
  movups xmm1, [rcx]
  movaps xmm2, xmm1
  pslldq xmm2, 4
  addps xmm1, xmm2

  movups xmm2, xmm1
  pslldq xmm2, 8
  addps xmm1, xmm2
  addps xmm0, xmm1
  movups [rdx], xmm0
  pshufd xmm0, xmm0, $FF  //xmm0 <- 4 x s[4*I - 1]
  add rcx, 16
  add rdx, 16

  movups xmm1, [rcx]
  movaps xmm2, xmm1
  pslldq xmm2, 4
  addps xmm1, xmm2
  movaps xmm2, xmm1
  pslldq xmm2, 8
  addps xmm1, xmm2
  addps xmm0, xmm1
  movups [rdx], xmm0
  pshufd xmm0, xmm0, $FF // xmm0 <- 4 x s[8*I - 1]
  add rcx, 16
  add rdx, 16
{$endif}
  dec r8
  jnz @L
{$ifdef AVX}
  vzeroupper
{$endif}
@rest:
  and r9, 7
  jz @end
  movd eax, xmm0
@Lrest:
  addss xmm0, [rcx]
  movss [rdx], xmm0
  add rcx, 4
  add rdx, 4
  dec r9
  jnz @Lrest
@end:
end;
{$else}
var pEnd: PByte;
    s: Single;
begin
  pEnd := PByte(aData) + aCount * cF32Sz;
  s := 0;
  while PByte(aData) < pEnd do begin
    s := s + aData^;
    aRes^ := s;
    Inc(aData);
    Inc(aRes);
  end;
end;
{$endif}

procedure cvAccum(aData, aRes: PDouble; aCount: NativeInt);
var pEnd: PByte;
    s: Double;
begin
  pEnd := PByte(aData) + aCount * cF64Sz;
  s := 0;
  while PByte(aData) < pEnd do begin
    s := s + aData^;
    aRes^ := s;
    Inc(aData);
    Inc(aRes);
  end;
end;

procedure svAccum(aData: PSingle; aDataStep: NativeInt;
  aRes: PSingle; aResStep: NativeInt; aCount: NativeInt);
var pEnd: PByte;
    s: Double;
begin
  Assert(aDataStep <> 0);

  pEnd := PByte(aData) + aCount * aDataStep;
  s := 0;
  while PByte(aData) <> pEnd do begin
    s := s + aData^;
    aRes^ := s;
    Inc(PByte(aData), aDataStep);
    Inc(PByte(aRes), aResStep);
  end;
end;

{$endregion}

{$region 'cvMinMax'}

procedure cvMinMax(pData: PSingle; aCount: NativeInt; var aMin, aMax: Single);
{$if defined(ASMx86)}
asm
  // EAX <- pData, EDX <- aCount, ECX <- @aMin, [EBP + 8] <- @aMax
{$ifdef DEBUG}
  cmp edx, 0
  jg @begin
  call RaiseNotPositiveLength
{$endif}
@begin:
  push ecx

  movd xmm0, [eax] // init Min value
  movss xmm1, xmm0
  shufps xmm0, xmm1, 0 // xmm0 <- 4 x init Min value
  movapd xmm1, xmm0    // xmm1 <- 4 x init Max value

  mov ecx, edx
  shr ecx, 2
  jz @rest
@L:
  movups xmm2, [eax]
  minps xmm0, xmm2
  maxps xmm1, xmm2
  add eax, 16
  dec ecx
  jnz @L

  movhlps xmm2, xmm0
  minps xmm0, xmm2
  movsd xmm2, xmm0
  shufps xmm2, xmm0, $1
  minss xmm0, xmm2  // xmm0[0:31] <- current Min

  movhlps xmm2, xmm1
  maxps xmm1, xmm2
  movsd xmm2, xmm1
  shufps xmm2, xmm1, $1
  maxss xmm1, xmm2 // xmm1[0:31] <- current Max

@rest:
  and edx, 3
  jz @end
@Lrest:
  movd xmm2, [eax]
  minss xmm0, xmm2
  maxss xmm1, xmm2
  add eax, 4
  dec edx
  jnz @Lrest
@end:
  pop ecx
  movd [ecx], xmm0 // Min
  mov ecx, [ebp + 8]
  movd [ecx], xmm1 // Max
end;
{$elseif defined(ASMx64)}
asm
  // RCX <- pData, RDX <- aCount, R8 <- @aMin, R9 <- @aMax
{$ifdef DEBUG}
  cmp rdx, 0
  jg @begin
  sub rsp, 40
  call RaiseNotPositiveLength
{$endif}
@begin:
  mov rax, rcx
  movd xmm0, [rax] // init Min value
  movss xmm1, xmm0
  shufps xmm0, xmm1, 0 // xmm0 <- 4 x init Min value
  movapd xmm1, xmm0    // xmm1 <- 4 x init Max value

  mov rcx, rdx
  shr rcx, 2
  jz @rest
@L:
  movups xmm2, [rax]
  minps xmm0, xmm2
  maxps xmm1, xmm2
  add rax, 16
  dec rcx
  jnz @L

  movhlps xmm2, xmm0
  minps xmm0, xmm2
  movsd xmm2, xmm0
  shufps xmm2, xmm0, $1
  minss xmm0, xmm2  // xmm0[0:31] <- current Min

  movhlps xmm2, xmm1
  maxps xmm1, xmm2
  movsd xmm2, xmm1
  shufps xmm2, xmm1, $1
  maxss xmm1, xmm2 // xmm1[0:31] <- current Max

@rest:
  and rdx, 3
  jz @end
@Lrest:
  movd xmm2, [rax]
  minss xmm0, xmm2
  maxss xmm1, xmm2
  add rax, 4
  dec rdx
  jnz @Lrest
@end:
  movd [r8], xmm0 // Min
  movd [r9], xmm1 // Max
end;
{$else}
var pEnd: PByte;
    v: Single;
begin
  Assert(aCount > 0);
  aMin := pData^;
  aMax := aMin;
  pEnd := PByte(pData) + aCount * SizeOf(Single);
  Inc(pData);
  while PByte(pData) < pEnd do begin
    v := pData^;
    if v < aMin then
      aMin := v
    else
    if v > aMax then
      aMax := v;
    Inc(pData);
  end;
end;
{$endif}

procedure cvMinMax(pData: PDouble; aCount: NativeInt; var aMin, aMax: Double);
{$if defined(ASMx64)}
{$ifdef FPC}{$CODEALIGN PROC=16}{$else}{$CODEALIGN 16}{$endif}
// RCX <- pData, RDX <- aCount, R8 <- @aMin, R9 <- @aMax
asm
{$ifdef DEBUG}
  cmp rdx, 0
  jg @begin
  sub rsp, 40
  call RaiseNotPositiveLength
@begin:
{$endif}
  movddup xmm0, [rcx] // xmm0 <- pData[0] as min
  movapd xmm1, xmm0   // xmm1 <- pData[0] as max
  mov rax, rdx
  shr rdx, 2
  jz @rest
@L:
  movupd xmm2, [rcx]
  minpd xmm0, xmm2
  maxpd xmm1, xmm2
  add rcx, 16
  movupd xmm2, [rcx]
  minpd xmm0, xmm2
  maxpd xmm1, xmm2
  add rcx, 16
  dec rdx
  jnz @L

  movhlps xmm2, xmm0
  minsd xmm0, xmm2
  movhlps xmm2, xmm1
  maxsd xmm1, xmm2
@rest:
  and rax, 3
  jz @end
@Lrest:
  movq xmm2, [rcx]
  minsd xmm0, xmm2
  maxsd xmm1, xmm2
  add rcx, 8
  dec rax
  jnz @Lrest
@end:
  movq [r8], xmm0
  movq [r9], xmm1
end;
{$else}
var pEnd: PByte;
    v: Double;
begin
  Assert(aCount > 0);
  aMin := pData^;
  aMax := aMin;
  pEnd := PByte(pData) + aCount * SizeOf(Double);
  Inc(pData);
  while PByte(pData) < pEnd do begin
    v := pData^;
    if v < aMin then
      aMin := v
    else
    if v > aMax then
      aMax := v;
    Inc(pData);
  end;
end;
{$endif}

procedure cvMaxPos(pData: PSingle; aCount: NativeInt; var aPos: NativeInt);
var p, pEnd: PByte;
    v, ma: Single;
begin
  Assert(aCount > 0);
  ma := pData^;
  aPos := 0;
  p := PByte(pData);
  pEnd := p + aCount * cF32Sz;
  while p < pEnd do begin
    v := PSingle(p)^;
    if v > ma then begin
      ma := v;
      aPos := (p - PByte(pData)) shr 2;
    end;
    Inc(p, cF32Sz);
  end;
end;

{$endregion}

{$region 'cvAbsMax'}

procedure cvAbsMax(pData: PSingle; aCount: NativeInt; var aMax: Single);
var pEnd: PByte;
    v: Single;
begin
  Assert(aCount > 0);
  pEnd := PByte(pData) + aCount * SizeOf(Single);
  aMax := Abs(pData^);
  Inc(pData);
  while PByte(pData) < pEnd do begin
    v := Abs(pData^);
    if v > aMax then
      aMax := v;
    Inc(pData);
  end;
end;

procedure cvAbsMax(pData: PDouble; aCount: NativeInt; var aMax: Double);
{$if defined(ASMx86)}
// EAX <- pData, EDX <- aCount, ECX <- @aMax
asm
{$ifdef DEBUG}
  cmp edx, 0
  jg @begin
  call RaiseNotPositiveLength
{$endif}
@begin:
  push edi
  mov edi, ecx
  movddup xmm0, [eax]
{$ifdef FPC}
  movddup xmm1, [rip + cAbsMaskF64]
{$else}
  movddup xmm1, cAbsMaskF64
{$endif}
  andpd xmm0, xmm1
  mov ecx, edx
  shr ecx, 2
  jz @rest
@L:
  movupd xmm2, [eax]
  andpd xmm2, xmm1
  maxpd xmm0, xmm2
  add eax, 16

  movupd xmm2, [eax]
  andpd xmm2, xmm1
  maxpd xmm0, xmm2
  add eax, 16
  dec ecx
  jnz @L

  movhlps xmm2, xmm0
  maxsd xmm0, xmm2
@rest:
  and edx, 3
  jz @end
@Lrest:
  movq xmm2, [eax]
  andpd xmm2, xmm1
  maxps xmm0, xmm2
  add eax, 8
  dec edx
  jnz @Lrest
@end:
  movq [edi], xmm0
  pop edi
end;
{$elseif defined(ASMx64)}
{$ifdef FPC}{$CODEALIGN PROC=16}{$else}{$CODEALIGN 16}{$endif}
// RCX <- pData, RDX <- aCount, R8 <- @aMax
asm
{$ifdef DEBUG}
  cmp rdx, 0
  jg @begin
  sub rsp, 40
  call RaiseNotPositiveLength
{$endif}
@begin:
  movddup xmm0, [rcx]
  movddup xmm1, [rip + cAbsMaskF64]
  andpd xmm0, xmm1
  mov rax, rdx
  shr rax, 2
  jz @rest
@L:
  movupd xmm2, [rcx]
  andpd xmm2, xmm1
  maxpd xmm0, xmm2
  add rcx, 16

  movupd xmm2, [rcx]
  andpd xmm2, xmm1
  maxpd xmm0, xmm2
  add rcx, 16
  dec eax
  jnz @L

  movhlps xmm2, xmm0
  maxsd xmm0, xmm2
@rest:
  mov rax, rdx
  and rax, 3
  jz @end
@Lrest:
  movq xmm2, [rcx]
  andpd xmm2, xmm1
  maxps xmm0, xmm2
  add rcx, 8
  dec eax
  jnz @Lrest
@end:
  movq [r8], xmm0
end;
{$else}
var pEnd: PByte;
    v: Double;
begin
  Assert(aCount > 0);
  pEnd := PByte(pData) + aCount * SizeOf(Double);
  aMax := Abs(pData^);
  Inc(pData);
  while PByte(pData) < pEnd do begin
    v := Abs(pData^);
    if v > aMax then
      aMax := v;
    Inc(pData);
  end;
end;
{$endif}

{$endregion}

end.
