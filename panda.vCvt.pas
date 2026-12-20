unit panda.vCvt;

interface

procedure cvt_UI8I32(N: NativeInt; X: PByte; IncX: NativeInt; Y: PByte; IncY: NativeInt);
procedure cvt_UI8I64(N: NativeInt; X: PByte; IncX: NativeInt; Y: PByte; IncY: NativeInt);
procedure cvt_UI16I32(N: NativeInt; X: PByte; IncX: NativeInt; Y: PByte; IncY: NativeInt);
procedure cvt_UI16I64(N: NativeInt; X: PByte; IncX: NativeInt; Y: PByte; IncY: NativeInt);
procedure cvt_UI8F32(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; Yinc: NativeInt);
procedure cvt_I32F32(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_I32F64(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_I32I64(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_I32C128(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_I64F64(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_I64C128(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_F32UI8(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_F32F64(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_F64F32(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_F64C128(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_I32UI8(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_I32UI16(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_I64UI8(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_I64UI16(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_F64UI8(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_F64UI16(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure cvt_I64F32(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);

procedure NormalizeZero_F32(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
procedure NormalizeZero_F64(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);

implementation

uses
    panda.cvCvt
  , panda.Nums
  ;

procedure cvt_UI8I32(N: NativeInt; X: PByte; IncX: NativeInt; Y: PByte; IncY: NativeInt);
var pEnd: PByte;
begin
  pEnd := Y + N * IncY;
  while Y <> pEnd do begin
    PInteger(Y)^ := PByte(X)^;
    Inc(X, IncX);
    Inc(Y, IncY);
  end;
end;

procedure cvt_UI8I64(N: NativeInt; X: PByte; IncX: NativeInt; Y: PByte; IncY: NativeInt);
var pEnd: PByte;
begin
  pEnd := Y + N * IncY;
  while Y <> pEnd do begin
    PInt64(Y)^ := PByte(X)^;
    Inc(X, IncX);
    Inc(Y, IncY);
  end;
end;

procedure cvt_UI16I32(N: NativeInt; X: PByte; IncX: NativeInt; Y: PByte; IncY: NativeInt);
var pEnd: PByte;
begin
  pEnd := Y + N * IncY;
  while Y <> pEnd do begin
    PInteger(Y)^ := PWord(X)^;
    Inc(X, IncX);
    Inc(Y, IncY);
  end;
end;

procedure cvt_UI16I64(N: NativeInt; X: PByte; IncX: NativeInt; Y: PByte; IncY: NativeInt);
var pEnd: PByte;
begin
  pEnd := Y + N * IncY;
  while Y <> pEnd do begin
    PInt64(Y)^ := PWord(X)^;
    Inc(X, IncX);
    Inc(Y, IncY);
  end;
end;

procedure cvt_I32UI8(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
    v: Integer;
begin
  if (XInc = SizeOf(Integer)) and (YInc = SizeOf(Byte)) then begin
    clip(PInteger(X), PByte(Y), N);
    exit;
  end;

  pEnd := Y + N * YInc;
  while Y <> pEnd do begin
    v := PInteger(X)^;
    if v < 0 then
      PByte(Y)^ := 0
    else if v > 255 then
      PByte(Y)^ := 255
    else
      PByte(Y)^ := v;
    Inc(X, XInc);
    Inc(Y, YInc);
  end;
end;

procedure cvt_I32UI16(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
    v: Integer;
begin
  if (XInc = SizeOf(Integer)) and (YInc = SizeOf(Word)) then begin
    clip(PInteger(X), PWord(Y), N);
    exit;
  end;

  pEnd := Y + N * YInc;
  while Y <> pEnd do begin
    v := PInteger(X)^;
    if v < 0 then
      PWord(Y)^ := 0
    else if v > 65535 then
      PWord(Y)^ := 65535
    else
      PWord(Y)^ := v;
    Inc(X, XInc);
    Inc(Y, YInc);
  end;
end;

procedure cvt_I64UI8(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
    v: Int64;
begin
  if (XInc = SizeOf(Int64)) and (YInc = SizeOf(Byte)) then begin
    clip(PInt64(X), PByte(Y), N);
    exit;
  end;

  pEnd := Y + N * YInc;
  while Y <> pEnd do begin
    v := PInt64(X)^;
    if v < 0 then
      PByte(Y)^ := 0
    else if v > 255 then
      PByte(Y)^ := 255
    else
      PByte(Y)^ := v;
    Inc(X, XInc);
    Inc(Y, YInc);
  end;
end;

procedure cvt_I64UI16(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
    v: Int64;
begin
  if (XInc = SizeOf(Int64)) and (YInc = SizeOf(Word)) then begin
    clip(PInt64(X), PWord(Y), N);
    exit;
  end;

  pEnd := Y + N * YInc;
  while Y <> pEnd do begin
    v := PInt64(X)^;
    if v < 0 then
      PWord(Y)^ := 0
    else if v > 65535 then
      PWord(Y)^ := 65535
    else
      PWord(Y)^ := v;
    Inc(X, XInc);
    Inc(Y, YInc);
  end;
end;

procedure cvt_F64UI8(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
    v: Double;
begin
  if (XInc = SizeOf(Double)) and (YInc = SizeOf(Byte)) then begin
    clip(PDouble(X), PByte(Y), N);
    exit;
  end;

  pEnd := Y + N * YInc;
  while Y <> pEnd do begin
    v := PDouble(X)^;
    if v < 0 then
      PByte(Y)^ := 0
    else if v > 255 then
      PByte(Y)^ := 255
    else
      PByte(Y)^ := Round(v);
    Inc(X, XInc);
    Inc(Y, YInc);
  end;
end;

procedure cvt_F64UI16(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
    v: Double;
begin
  if (XInc = SizeOf(Double)) and (YInc = SizeOf(Word)) then begin
    clip(PDouble(X), PWord(Y), N);
    exit;
  end;

  pEnd := Y + N * YInc;
  while Y <> pEnd do begin
    v := PDouble(X)^;
    if v < 0 then
      PWord(Y)^ := 0
    else if v > 65535 then
      PWord(Y)^ := 65535
    else
      PWord(Y)^ := Round(v);
    Inc(X, XInc);
    Inc(Y, YInc);
  end;
end;

procedure cvt_I64F32(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
    v: Double;
begin
  if (XInc = SizeOf(Int64)) and (YInc = SizeOf(Single)) then begin
    cvt(PInt64(X), PSingle(Y), N);
    exit;
  end;

  pEnd := Y + N * YInc;
  while Y <> pEnd do begin
    v := PInt64(X)^;
    PSingle(Y)^ := v;
    Inc(X, XInc);
    Inc(Y, YInc);
  end;
end;

procedure cvt_UI8F32(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; Yinc: NativeInt);
var pEnd: PByte;
begin
  if (XInc <> SizeOf(Byte)) or (YInc <> SizeOf(Single)) then begin
    pEnd := Y + YInc * N;
    while Y <> pEnd do begin
      PSingle(Y)^ := X^;
      Inc(X, XInc);
      Inc(Y, YInc);
    end;
  end else
    cvt(PByte(X), PSingle(Y), N);
end;

procedure cvt_I32F32(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  if (XInc <> SizeOf(Integer)) or (YInc <> SizeOf(Single)) then begin
    pEnd := Y + YInc * N;
    while Y <> pEnd do begin
      PSingle(Y)^ := PInteger(X)^;
      Inc(X, XInc);
      Inc(Y, YInc);
    end;
  end else
    cvt(PInteger(X), PSingle(Y), N);
end;

procedure cvt_I32F64(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  if (XInc <> SizeOf(Integer)) or (YInc <> SizeOf(Double)) then begin
    pEnd := Y + YInc * N;
    while Y <> pEnd do begin
      PDouble(Y)^ := PInteger(X)^;
      Inc(X, XInc);
      Inc(Y, YInc);
    end;
  end else
    cvt(PInteger(X), PDouble(Y), N);
end;

procedure cvt_I32I64(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  if (XInc <> SizeOf(Integer)) or (YInc <> SizeOf(Int64)) then begin
    pEnd := Y + YInc * N;
    while Y <> pEnd do begin
      PInt64(Y)^ := PInteger(X)^;
      Inc(X, XInc);
      Inc(Y, YInc);
    end;
  end else
    cvt(PInteger(X), PInt64(Y), N);
end;

procedure cvt_I32C128(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  pEnd := Y + YInc * N;
  while Y <> pEnd do begin
    with PCmplx128(Y)^ do begin
      Re := PInteger(X)^;
      Im := 0;
    end;
    Inc(X, XInc);
    Inc(Y, YInc);
  end;
end;

procedure cvt_I64F64(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  if (XInc <> SizeOf(Int64)) or (YInc <> SizeOf(Double)) then begin
    pEnd := Y + YInc * N;
    while Y <> pEnd do begin
      PDouble(Y)^ := PInt64(X)^;
      Inc(X, XInc);
      Inc(Y, YInc);
    end;
  end else
    cvt(PInt64(X), PDouble(Y), N);
end;

procedure cvt_I64C128(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  pEnd := Y + YInc * N;
  while Y <> pEnd do begin
    with PCmplx128(Y)^ do begin
      Re := PInt64(X)^;
      Im := 0;
    end;
    Inc(X, XInc);
    Inc(Y, YInc);
  end;
end;

procedure cvt_F32UI8(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
    s: NativeInt;
begin
  if (XInc <> cF32Sz) or (YInc <> SizeOf(Byte)) then begin
    pEnd := Y + YInc * N;
    while Y <> pEnd do begin
      s := Round(PSingle(X)^);
      if s < 0 then
        Y^ := 0
      else if s > 255 then
        Y^ := 255
      else
        Y^ := s;
      Inc(X, XInc);
      Inc(Y, YInc);
    end;
  end else
    cvt(PSingle(X), PByte(Y), N);
end;

procedure cvt_F32F64(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  if (XInc <> cF32Sz) or (YInc <> cF64Sz) then begin
    pEnd := Y + YInc * N;
    while Y <> pEnd do begin
      PDouble(Y)^ := PSingle(X)^;
      Inc(X, XInc);
      Inc(Y, YInc);
    end;
  end else
    cvt(PSingle(X), PDouble(Y), N);
end;

procedure cvt_F64F32(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  if (XInc <> cF64Sz) or (YInc <> cF32Sz) then begin
    pEnd := Y + YInc * N;
    while Y <> pEnd do begin
      PSingle(Y)^ := PDouble(X)^;
      Inc(X, XInc);
      Inc(Y, YInc);
    end;
  end else
    cvt(PDouble(X), PSingle(Y), N);
end;

procedure cvt_F64C128(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  pEnd := Y + YInc * N;
  while Y <> pEnd do begin
    with PCmplx128(Y)^ do begin
      Re := PDouble(X)^;
      Im := 0;
    end;
    Inc(X, XInc);
    Inc(Y, YInc);
  end;
end;

procedure NormalizeZero_F32(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  if (XInc <> cF32Sz) or (YInc <> cF32Sz) then begin
    pEnd := X + N * XInc;
    while X < pEnd do begin
      if (PUInt32(X)^ and $7FFFFFFF) <> 0 then
        PSingle(Y)^ := PSingle(X)^
      else
        PSingle(Y)^ := 0;
      Inc(X, XInc);
      Inc(Y, YInc);
    end;
  end else
    NormalizeZero(PSingle(X), PSingle(Y), N);
end;

procedure NormalizeZero_F64(N: NativeInt; X: PByte; XInc: NativeInt; Y: PByte; YInc: NativeInt);
var pEnd: PByte;
begin
  if (XInc <> cF64Sz) or (YInc <> cF64Sz) then begin
    pEnd := X + N * XInc;
    while X < pEnd do begin
      if (PUInt64(X)^ and $7FFFFFFFFFFFFFFF) <> 0 then
        PDouble(Y)^ := PDouble(X)^
      else
        PDouble(Y)^ := 0;
      Inc(X, XInc);
      Inc(Y, YInc);
    end;
  end else
    NormalizeZero(PDouble(X), PDouble(Y), N);
end;

end.
