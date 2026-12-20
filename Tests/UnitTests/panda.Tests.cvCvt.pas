unit panda.Tests.cvCvt;

interface

uses
    TestFramework
  , panda.Tests.NDATestCase
  , panda.Intfs
  , panda.Arrays
  , panda.vCvt
  , panda.Nums
  , panda.cvCvt
  , System.SysUtils
  , System.Math
  ;

type
  TCvtTests = class(TNDATestCase)
  protected const
    stol = 1e-6;
    dtol = 1e-12;
  published
    procedure TestCvtUI8F32_2;
    procedure TestCvtUI8F32_4;
    procedure TestCvtUI8F32_6;
    procedure TestCvtF32UI8_2;
    procedure TestCvtF32UI8_4;
    procedure TestCvtF32UI8_6;
    procedure TestCvtI32F32_2;
    procedure TestCvtI32F32_4;
    procedure TestCvtI32F32_6;
    procedure TestCvtI32F64_0;
    procedure TestCvtI32F64_1;
    procedure TestCvtI32F64_2;
    procedure TestCvtI32F64_3;
    procedure TestCvtI32F64_4;
    procedure TestCvtI32F64_5;
    procedure TestCvtI32F64_6;
    procedure TestCvtI32F64_7;
    procedure TestCvtI32F64_8;
    procedure TestCvtI32F64_9;
    procedure TestCvtI32F64_Unaligned;
    procedure TestCvtI32I64_2;
    procedure TestCvtI32I64_4;
    procedure TestCvtI32I64_6;
    procedure TestCvtI64F64_3;
    procedure TestCvtI64F64_4;
    procedure TestCvtI64F64_5;
    procedure TestCvtF32F64_2;
    procedure TestCvtF32F64_4;
    procedure TestCvtF32F64_6;
    procedure TestCvtF64F32_2;
    procedure TestCvtF64F32_4;
    procedure TestCvtF64F32_6;
  end;

  TClipTests = class(TNDATestCase)
  published
    procedure TestClipI32UI8_Bounds;
    procedure TestClipI32UI8_CountsUnaligned;
    procedure TestClipI32UI16_Bounds;
    procedure TestClipI32UI16_CountsUnaligned;
    procedure TestClipI64UI8_Bounds;
    procedure TestClipI64UI8_CountsUnaligned;
    procedure TestClipI64UI16_Bounds;
    procedure TestClipI64UI16_CountsUnaligned;
    procedure TestClipF64UI8_Bounds;
    procedure TestClipF64UI8_CountsUnaligned;
    procedure TestClipF64UI16_Bounds;
    procedure TestClipF64UI16_CountsUnaligned;
    procedure TestClipF64UI8_Rounding;
    procedure TestClipF64UI16_Rounding;
  end;

  TByteSwappingTests = class(TNDATestCase)
  published
    procedure SwapInPlace16_4;
    procedure SwapInPlace16_5;
    procedure SwapInPlace32_4;
    procedure SwapInPlace64_2;
  end;

  TNormZeroTests = class(TNDATestCase)
  protected const
    sTol = 1e-6;
    dTol = 1e-12;
  published
    procedure NormZeroF32_4;
    procedure NormZeroF32_5;
    procedure NormZeroF64_4;
    procedure NormZeroF64_5;
  end;

implementation

{$region 'TClipTests'}

procedure TClipTests.TestClipI32UI8_Bounds;
var x: TArray<Integer>;
    y, expected: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Integer>.Create(Low(Integer), -1, 0, 1, 254, 255, 256, 32767, 32768,
    65534, 65535, 65536, High(Integer), Low(Integer), 255);
  expected := TArray<Byte>.Create(0, 0, 0, 1, 254, 255, 255, 255, 255,
    255, 255, 255, 255, 0, 255);
  SetLength(y, Length(x));

  clip(PInteger(x), PByte(y), Length(x));

  I := 0;
  while I < Length(y) do begin
    CheckEquals(Integer(expected[I]), Integer(y[I]));
    Inc(I);
  end;
end;

procedure TClipTests.TestClipI32UI8_CountsUnaligned;
var x: TArray<Integer>;
    y, expected: TArray<Byte>;
    srcIdx, dstIdx, count, I: Integer;
begin
  x := TArray<Integer>.Create(Low(Integer), -1, 0, 1, 254,
    255, 256, 32768, High(Integer), 17);
  expected := TArray<Byte>.Create(0, 0, 0, 1, 254,
    255, 255, 255, 255, 17);
  SetLength(y, 13);
  srcIdx := 0;
  if NativeUInt(@x[srcIdx]) and 15 = 0 then
    Inc(srcIdx);
  dstIdx := 1;
  if NativeUInt(@y[dstIdx]) and 15 = 0 then
    Inc(dstIdx);

  clip(PInteger(nil), PByte(nil), 0);

  count := 0;
  while count <= 9 do begin
    I := 0;
    while I < Length(y) do begin
      y[I] := 123;
      Inc(I);
    end;

    clip(PInteger(@x[srcIdx]), PByte(@y[dstIdx]), count);

    I := 0;
    while I < Length(y) do begin
      if (I >= dstIdx) and (I < dstIdx + count) then
        CheckEquals(Integer(expected[srcIdx + I - dstIdx]), Integer(y[I]))
      else
        CheckEquals(123, Integer(y[I]));
      Inc(I);
    end;
    Inc(count);
  end;
end;

procedure TClipTests.TestClipI32UI16_Bounds;
var x: TArray<Integer>;
    y, expected: TArray<Word>;
    I: Integer;
begin
  x := TArray<Integer>.Create(Low(Integer), -1, 0, 1, 254, 255, 256, 32767, 32768,
    65534, 65535, 65536, High(Integer), Low(Integer), 65535);
  expected := TArray<Word>.Create(0, 0, 0, 1, 254, 255, 256, 32767, 32768,
    65534, 65535, 65535, 65535, 0, 65535);
  SetLength(y, Length(x));

  clip(PInteger(x), PWord(y), Length(x));

  I := 0;
  while I < Length(y) do begin
    CheckEquals(Integer(expected[I]), Integer(y[I]));
    Inc(I);
  end;
end;

procedure TClipTests.TestClipI32UI16_CountsUnaligned;
var x: TArray<Integer>;
    y, expected: TArray<Word>;
    srcIdx, dstIdx, count, I: Integer;
begin
  x := TArray<Integer>.Create(Low(Integer), -1, 0, 1, 65534,
    65535, 65536, 32768, High(Integer), 17);
  expected := TArray<Word>.Create(0, 0, 0, 1, 65534,
    65535, 65535, 32768, 65535, 17);
  SetLength(y, 13);
  srcIdx := 0;
  if NativeUInt(@x[srcIdx]) and 15 = 0 then
    Inc(srcIdx);
  dstIdx := 1;
  if NativeUInt(@y[dstIdx]) and 15 = 0 then
    Inc(dstIdx);

  clip(PInteger(nil), PWord(nil), 0);

  count := 0;
  while count <= 9 do begin
    I := 0;
    while I < Length(y) do begin
      y[I] := 123;
      Inc(I);
    end;

    clip(PInteger(@x[srcIdx]), PWord(@y[dstIdx]), count);

    I := 0;
    while I < Length(y) do begin
      if (I >= dstIdx) and (I < dstIdx + count) then
        CheckEquals(Integer(expected[srcIdx + I - dstIdx]), Integer(y[I]))
      else
        CheckEquals(123, Integer(y[I]));
      Inc(I);
    end;
    Inc(count);
  end;
end;

procedure TClipTests.TestClipI64UI8_Bounds;
var x: TArray<Int64>;
    y, expected: TArray<Byte>;
    I: Integer;
begin
  x := TArray<Int64>.Create(Low(Int64), -(Int64(1) shl 32) + 1, -(Int64(1) shl 40), -1,
    0, 1, 254, 255, 256, (Int64(1) shl 32) + 1,
    Int64(1) shl 40, High(Int64), Low(Int64), High(Int64), 255);
  expected := TArray<Byte>.Create(0, 0, 0, 0, 0, 1, 254, 255, 255, 255,
    255, 255, 0, 255, 255);
  SetLength(y, Length(x));

  clip(PInt64(x), PByte(y), Length(x));

  I := 0;
  while I < Length(y) do begin
    CheckEquals(Integer(expected[I]), Integer(y[I]));
    Inc(I);
  end;
end;

procedure TClipTests.TestClipI64UI8_CountsUnaligned;
var x: TArray<Int64>;
    y, expected: TArray<Byte>;
    srcIdx, dstIdx, count, I: Integer;
begin
  x := TArray<Int64>.Create(Low(Int64), -1, 0, 1, 254,
    255, 256, 32768, High(Int64), 17);
  expected := TArray<Byte>.Create(0, 0, 0, 1, 254,
    255, 255, 255, 255, 17);
  SetLength(y, 13);
  srcIdx := 0;
  if NativeUInt(@x[srcIdx]) and 15 = 0 then
    Inc(srcIdx);
  dstIdx := 1;
  if NativeUInt(@y[dstIdx]) and 15 = 0 then
    Inc(dstIdx);

  clip(PInt64(nil), PByte(nil), 0);

  count := 0;
  while count <= 9 do begin
    I := 0;
    while I < Length(y) do begin
      y[I] := 123;
      Inc(I);
    end;

    clip(PInt64(@x[srcIdx]), PByte(@y[dstIdx]), count);

    I := 0;
    while I < Length(y) do begin
      if (I >= dstIdx) and (I < dstIdx + count) then
        CheckEquals(Integer(expected[srcIdx + I - dstIdx]), Integer(y[I]))
      else
        CheckEquals(123, Integer(y[I]));
      Inc(I);
    end;
    Inc(count);
  end;
end;

procedure TClipTests.TestClipI64UI16_Bounds;
var x: TArray<Int64>;
    y, expected: TArray<Word>;
    I: Integer;
begin
  x := TArray<Int64>.Create(Low(Int64), -(Int64(1) shl 32) + 1, -(Int64(1) shl 40), -1,
    0, 1, 65534, 65535, 65536, (Int64(1) shl 32) + 1,
    Int64(1) shl 40, High(Int64), Low(Int64), High(Int64), 65535);
  expected := TArray<Word>.Create(0, 0, 0, 0, 0, 1, 65534, 65535, 65535, 65535,
    65535, 65535, 0, 65535, 65535);
  SetLength(y, Length(x));

  clip(PInt64(x), PWord(y), Length(x));

  I := 0;
  while I < Length(y) do begin
    CheckEquals(Integer(expected[I]), Integer(y[I]));
    Inc(I);
  end;
end;

procedure TClipTests.TestClipI64UI16_CountsUnaligned;
var x: TArray<Int64>;
    y, expected: TArray<Word>;
    srcIdx, dstIdx, count, I: Integer;
begin
  x := TArray<Int64>.Create(Low(Int64), -1, 0, 1, 65534,
    65535, 65536, 32768, High(Int64), 17);
  expected := TArray<Word>.Create(0, 0, 0, 1, 65534,
    65535, 65535, 32768, 65535, 17);
  SetLength(y, 13);
  srcIdx := 0;
  if NativeUInt(@x[srcIdx]) and 15 = 0 then
    Inc(srcIdx);
  dstIdx := 1;
  if NativeUInt(@y[dstIdx]) and 15 = 0 then
    Inc(dstIdx);

  clip(PInt64(nil), PWord(nil), 0);

  count := 0;
  while count <= 9 do begin
    I := 0;
    while I < Length(y) do begin
      y[I] := 123;
      Inc(I);
    end;

    clip(PInt64(@x[srcIdx]), PWord(@y[dstIdx]), count);

    I := 0;
    while I < Length(y) do begin
      if (I >= dstIdx) and (I < dstIdx + count) then
        CheckEquals(Integer(expected[srcIdx + I - dstIdx]), Integer(y[I]))
      else
        CheckEquals(123, Integer(y[I]));
      Inc(I);
    end;
    Inc(count);
  end;
end;

procedure TClipTests.TestClipF64UI8_Bounds;
var x: TArray<Double>;
    y, expected: TArray<Byte>;
    I: Integer;
    oldMode: TRoundingMode;
begin
  x := TArray<Double>.Create(-1E300, -1, -0.0, 0, 0.499, 0.5, 0.501, 1.5, 2.5,
    254.5, 255, 255.25, 1E300);
  expected := TArray<Byte>.Create(0, 0, 0, 0, 0, 0, 1, 2, 2, 254, 255, 255, 255);
  SetLength(y, Length(x));

  oldMode := SetRoundMode(rmNearest);
  try
    clip(PDouble(x), PByte(y), Length(x));
  finally
    SetRoundMode(oldMode);
  end;

  I := 0;
  while I < Length(y) do begin
    CheckEquals(Integer(expected[I]), Integer(y[I]));
    Inc(I);
  end;
end;

procedure TClipTests.TestClipF64UI8_CountsUnaligned;
var x: TArray<Double>;
    y, expected: TArray<Byte>;
    srcIdx, dstIdx, count, I: Integer;
begin
  x := TArray<Double>.Create(-1E300, -1, 0, 1, 254,
    255, 256, 32768, 1E300, 17);
  expected := TArray<Byte>.Create(0, 0, 0, 1, 254,
    255, 255, 255, 255, 17);
  SetLength(y, 13);
  srcIdx := 0;
  if NativeUInt(@x[srcIdx]) and 15 = 0 then
    Inc(srcIdx);
  dstIdx := 1;
  if NativeUInt(@y[dstIdx]) and 15 = 0 then
    Inc(dstIdx);

  clip(PDouble(nil), PByte(nil), 0);

  count := 0;
  while count <= 9 do begin
    I := 0;
    while I < Length(y) do begin
      y[I] := 123;
      Inc(I);
    end;

    clip(PDouble(@x[srcIdx]), PByte(@y[dstIdx]), count);

    I := 0;
    while I < Length(y) do begin
      if (I >= dstIdx) and (I < dstIdx + count) then
        CheckEquals(Integer(expected[srcIdx + I - dstIdx]), Integer(y[I]))
      else
        CheckEquals(123, Integer(y[I]));
      Inc(I);
    end;
    Inc(count);
  end;
end;

procedure TClipTests.TestClipF64UI16_Bounds;
var x: TArray<Double>;
    y, expected: TArray<Word>;
    I: Integer;
    oldMode: TRoundingMode;
begin
  x := TArray<Double>.Create(-1E300, -1, -0.0, 0, 0.499, 0.5, 0.501, 1.5, 2.5,
    65534.5, 65535, 65535.25, 1E300);
  expected := TArray<Word>.Create(0, 0, 0, 0, 0, 0, 1, 2, 2, 65534, 65535, 65535, 65535);
  SetLength(y, Length(x));

  oldMode := SetRoundMode(rmNearest);
  try
    clip(PDouble(x), PWord(y), Length(x));
  finally
    SetRoundMode(oldMode);
  end;

  I := 0;
  while I < Length(y) do begin
    CheckEquals(Integer(expected[I]), Integer(y[I]));
    Inc(I);
  end;
end;

procedure TClipTests.TestClipF64UI16_CountsUnaligned;
var x: TArray<Double>;
    y, expected: TArray<Word>;
    srcIdx, dstIdx, count, I: Integer;
begin
  x := TArray<Double>.Create(-1E300, -1, 0, 1, 65534,
    65535, 65536, 32768, 1E300, 17);
  expected := TArray<Word>.Create(0, 0, 0, 1, 65534,
    65535, 65535, 32768, 65535, 17);
  SetLength(y, 13);
  srcIdx := 0;
  if NativeUInt(@x[srcIdx]) and 15 = 0 then
    Inc(srcIdx);
  dstIdx := 1;
  if NativeUInt(@y[dstIdx]) and 15 = 0 then
    Inc(dstIdx);

  clip(PDouble(nil), PWord(nil), 0);

  count := 0;
  while count <= 9 do begin
    I := 0;
    while I < Length(y) do begin
      y[I] := 123;
      Inc(I);
    end;

    clip(PDouble(@x[srcIdx]), PWord(@y[dstIdx]), count);

    I := 0;
    while I < Length(y) do begin
      if (I >= dstIdx) and (I < dstIdx + count) then
        CheckEquals(Integer(expected[srcIdx + I - dstIdx]), Integer(y[I]))
      else
        CheckEquals(123, Integer(y[I]));
      Inc(I);
    end;
    Inc(count);
  end;
end;

procedure TClipTests.TestClipF64UI8_Rounding;
var x: TArray<Double>;
    y: TArray<Byte>;
    oldMode: TRoundingMode;
    modeIdx, count, I, expected: Integer;
begin
  x := TArray<Double>.Create(-1E300, -0.25, 0, 0.25, 0.5, 0.75,
    1.5, 2.5, 254.25, 254.5, 254.75, 255, 255.25, 1E300);
  SetLength(y, Length(x));
  oldMode := GetRoundMode;
  try
    modeIdx := Ord(Low(TRoundingMode));
    while modeIdx <= Ord(High(TRoundingMode)) do begin
      SetRoundMode(TRoundingMode(modeIdx));
      count := 1;
      while count <= Length(x) do begin
        clip(PDouble(x), PByte(y), count);

        I := 0;
        while I < count do begin
          if x[I] < 0 then
            expected := 0
          else if x[I] > 255 then
            expected := 255
          else
            expected := Round(x[I]);

          CheckEquals(expected, Integer(y[I]));
          Inc(I);
        end;
        Inc(count);
      end;
      Inc(modeIdx);
    end;
  finally
    SetRoundMode(oldMode);
  end;
end;

procedure TClipTests.TestClipF64UI16_Rounding;
var x: TArray<Double>;
    y: TArray<Word>;
    oldMode: TRoundingMode;
    modeIdx, count, I, expected: Integer;
begin
  x := TArray<Double>.Create(-1E300, -0.25, 0, 0.25, 0.5, 0.75,
    1.5, 2.5, 65534.25, 65534.5, 65534.75, 65535, 65535.25, 1E300);
  SetLength(y, Length(x));
  oldMode := GetRoundMode;
  try
    modeIdx := Ord(Low(TRoundingMode));
    while modeIdx <= Ord(High(TRoundingMode)) do begin
      SetRoundMode(TRoundingMode(modeIdx));
      count := 1;
      while count <= Length(x) do begin
        clip(PDouble(x), PWord(y), count);

        I := 0;
        while I < count do begin
          if x[I] < 0 then
            expected := 0
          else if x[I] > 65535 then
            expected := 65535
          else
            expected := Round(x[I]);

          CheckEquals(expected, Integer(y[I]));
          Inc(I);
        end;
        Inc(count);
      end;
      Inc(modeIdx);
    end;
  finally
    SetRoundMode(oldMode);
  end;
end;

{$endregion}

{$region 'TCvtTests'}

procedure TCvtTests.TestCvtUI8F32_2;
var x: TArray<Byte>;
    y: TArray<Single>;
begin
  x := TArray<Byte>.Create(1, 2);
  y := TArray<Single>.Create(0, 0);

  cvt(PByte(x), PSingle(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
end;

procedure TCvtTests.TestCvtUI8F32_4;
var x: TArray<Byte>;
    y: TArray<Single>;
begin
  x := TArray<Byte>.Create(1, 2, 3, 4);
  y := TArray<Single>.Create(0, 0, 0, 0);

  cvt(PByte(x), PSingle(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
  CheckEquals(3, y[2], stol);
  CheckEquals(4, y[3], stol);
end;

procedure TCvtTests.TestCvtUI8F32_6;
var x: TArray<Byte>;
    y: TArray<Single>;
begin
  x := TArray<Byte>.Create(1, 2, 3, 4, 5, 6);
  y := TArray<Single>.Create(0, 0, 0, 0, 0, 0);

  cvt(PByte(x), PSingle(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
  CheckEquals(3, y[2], stol);
  CheckEquals(4, y[3], stol);
  CheckEquals(5, y[4], stol);
  CheckEquals(6, y[5], stol);
end;

procedure TCvtTests.TestCvtF32UI8_2;
var x: TArray<Single>;
    y: TArray<Byte>;
begin
  x := TArray<Single>.Create(1, 2);
  y := TArray<Byte>.Create(0, 0);

  cvt(PSingle(x), PByte(y), Length(x));

  CheckEquals(1, y[0]);
  CheckEquals(2, y[1]);


  x := TArray<Single>.Create(-1, 300);
  y := TArray<Byte>.Create(0, 0);

  cvt(PSingle(x), PByte(y), Length(x));

  CheckEquals(0,   y[0]);
  CheckEquals(255, y[1]);
end;

procedure TCvtTests.TestCvtF32UI8_4;
var x: TArray<Single>;
    y: TArray<Byte>;
begin
  x := TArray<Single>.Create(-1, 2, 300, 4);
  y := TArray<Byte>.Create(0, 0, 0, 0);

  cvt(PSingle(x), PByte(y), Length(x));

  CheckEquals(0,   y[0]);
  CheckEquals(2,   y[1]);
  CheckEquals(255, y[2]);
  CheckEquals(4,   y[3]);
end;

procedure TCvtTests.TestCvtF32UI8_6;
var x: TArray<Single>;
    y: TArray<Byte>;
begin
  x := TArray<Single>.Create(1, -2, 3, 400, 5, -1);
  y := TArray<Byte>.Create(0, 0, 0, 0, 0, 0);

  cvt(PSingle(x), PByte(y), Length(x));

  CheckEquals(1,   y[0]);
  CheckEquals(0,   y[1]);
  CheckEquals(3,   y[2]);
  CheckEquals(255, y[3]);
  CheckEquals(5,   y[4]);
  CheckEquals(0,   y[5]);
end;

procedure TCvtTests.TestCvtI32F32_2;
var x: TArray<Integer>;
    y: TArray<Single>;
begin
  x := TArray<Integer>.Create(1, 2);
  y := TArray<Single>.Create(0, 0);

  cvt(PInteger(x), PSingle(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
end;

procedure TCvtTests.TestCvtI32F32_4;
var x: TArray<Integer>;
    y: TArray<Single>;
begin
  x := TArray<Integer>.Create(1, 2, 3, 4);
  y := TArray<Single>.Create(0, 0, 0, 0);

  cvt(PInteger(x), PSingle(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
  CheckEquals(3, y[2], stol);
  CheckEquals(4, y[3], stol);
end;

procedure TCvtTests.TestCvtI32F32_6;
var x: TArray<Integer>;
    y: TArray<Single>;
begin
  x := TArray<Integer>.Create(1, 2, 3, 4, 5, 6);
  y := TArray<Single>.Create(0, 0, 0, 0, 0, 0);

  cvt(PInteger(x), PSingle(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
  CheckEquals(3, y[2], stol);
  CheckEquals(4, y[3], stol);
  CheckEquals(5, y[4], stol);
  CheckEquals(6, y[5], stol);
end;

procedure TCvtTests.TestCvtI32F64_0;
var x: Integer;
    y: Double;
begin
  x := 123;
  y := -456;

  cvt(PInteger(@x), PDouble(@y), 0);

  CheckEquals(-456, y, 0);
end;

procedure TCvtTests.TestCvtI32F64_1;
var x: TArray<Integer>;
    y: TArray<Double>;
begin
  x := TArray<Integer>.Create(Low(Integer));
  y := TArray<Double>.Create(0);

  cvt(PInteger(x), PDouble(y), Length(x));

  CheckEquals([-2147483648.0], y, 0);
end;

procedure TCvtTests.TestCvtI32F64_2;
var x: TArray<Integer>;
    y: TArray<Double>;
begin
  x := TArray<Integer>.Create(High(Integer), -16777217);
  y := TArray<Double>.Create(0, 0);

  cvt(PInteger(x), PDouble(y), Length(x));

  CheckEquals([2147483647.0, -16777217.0], y, 0);
end;

procedure TCvtTests.TestCvtI32F64_3;
var x: TArray<Integer>;
    y: TArray<Double>;
begin
  x := TArray<Integer>.Create(16777215, 16777216, 16777217);
  y := TArray<Double>.Create(0, 0, 0);

  cvt(PInteger(x), PDouble(y), Length(x));

  CheckEquals([16777215.0, 16777216.0, 16777217.0], y, 0);
end;

procedure TCvtTests.TestCvtI32F64_4;
var x: TArray<Integer>;
    y: TArray<Double>;
begin
  x := TArray<Integer>.Create(Low(Integer), High(Integer), 0, -1);
  y := TArray<Double>.Create(0, 0, 0, 0);

  cvt(PInteger(x), PDouble(y), Length(x));

  CheckEquals([-2147483648.0, 2147483647.0, 0.0, -1.0], y, 0);
end;

procedure TCvtTests.TestCvtI32F64_5;
var x: TArray<Integer>;
    y: TArray<Double>;
begin
  x := TArray<Integer>.Create(1, -2, 16777217, -16777217, High(Integer));
  y := TArray<Double>.Create(0, 0, 0, 0, 0);

  cvt(PInteger(x), PDouble(y), Length(x));

  CheckEquals([1.0, -2.0, 16777217.0, -16777217.0, 2147483647.0], y, 0);
end;

procedure TCvtTests.TestCvtI32F64_6;
var x: TArray<Integer>;
    y: TArray<Double>;
begin
  x := TArray<Integer>.Create(-16777215, -16777216, -16777217, 0, Low(Integer), High(Integer));
  y := TArray<Double>.Create(0, 0, 0, 0, 0, 0);

  cvt(PInteger(x), PDouble(y), Length(x));

  CheckEquals([-16777215.0, -16777216.0, -16777217.0, 0.0, -2147483648.0, 2147483647.0], y, 0);
end;

procedure TCvtTests.TestCvtI32F64_7;
var x: TArray<Integer>;
    y: TArray<Double>;
begin
  x := TArray<Integer>.Create(0, -1, 2, -3, Low(Integer), High(Integer), -16777217);
  y := TArray<Double>.Create(0, 0, 0, 0, 0, 0, 0);

  cvt(PInteger(x), PDouble(y), Length(x));

  CheckEquals([0.0, -1.0, 2.0, -3.0, -2147483648.0, 2147483647.0, -16777217.0], y, 0);
end;

procedure TCvtTests.TestCvtI32F64_8;
var x: TArray<Integer>;
    y: TArray<Double>;
begin
  x := TArray<Integer>.Create(Low(Integer), -16777217, -1, 0, 1, 16777217, High(Integer), -42);
  y := TArray<Double>.Create(0, 0, 0, 0, 0, 0, 0, 0);

  cvt(PInteger(x), PDouble(y), Length(x));

  CheckEquals([-2147483648.0, -16777217.0, -1.0, 0.0, 1.0, 16777217.0, 2147483647.0, -42.0], y, 0);
end;

procedure TCvtTests.TestCvtI32F64_9;
var x: TArray<Integer>;
    y: TArray<Double>;
begin
  x := TArray<Integer>.Create(9, -8, 7, -6, 5, -4, 3, -2, Low(Integer));
  y := TArray<Double>.Create(0, 0, 0, 0, 0, 0, 0, 0, 0);

  cvt(PInteger(x), PDouble(y), Length(x));

  CheckEquals([9.0, -8.0, 7.0, -6.0, 5.0, -4.0, 3.0, -2.0, -2147483648.0], y, 0);
end;

procedure TCvtTests.TestCvtI32F64_Unaligned;
var x: TArray<Integer>;
    y: TArray<Double>;
    srcIdx, dstIdx, I: Integer;
    expected: Double;
begin
  x := TArray<Integer>.Create(0, Low(Integer), High(Integer), 1, -1,
    16777217, -16777217, 16777215, -16777215, 42);
  SetLength(y, 12);
  I := 0;
  while I < Length(y) do begin
    y[I] := -1234;
    Inc(I);
  end;
  srcIdx := 0;
  if NativeUInt(@x[srcIdx]) and 15 = 0 then
    Inc(srcIdx);
  dstIdx := 1;
  if NativeUInt(@y[dstIdx]) and 15 = 0 then
    Inc(dstIdx);

  cvt(PInteger(@x[srcIdx]), PDouble(@y[dstIdx]), 9);

  I := 0;
  while I < dstIdx do begin
    CheckEquals(-1234, y[I], 0);
    Inc(I);
  end;
  I := 0;
  while I < 9 do begin
    expected := x[srcIdx + I];
    CheckEquals(expected, y[dstIdx + I], 0);
    Inc(I);
  end;
  I := dstIdx + 9;
  while I < Length(y) do begin
    CheckEquals(-1234, y[I], 0);
    Inc(I);
  end;
end;

procedure TCvtTests.TestCvtI32I64_2;
var x: TArray<Integer>;
    y: TArray<Int64>;
begin
  x := TArray<Integer>.Create(1, 2);
  y := TArray<Int64>.Create(0, 0);

  cvt(PInteger(x), PInt64(y), Length(x));

  CheckEquals([1, 2], y);
end;

procedure TCvtTests.TestCvtI32I64_4;
var x: TArray<Integer>;
    y: TArray<Int64>;
begin
  x := TArray<Integer>.Create(1, 2, 3, 4);
  y := TArray<Int64>.Create(0, 0, 0, 0);

  cvt(PInteger(x), PInt64(y), Length(x));

  CheckEquals([1, 2, 3, 4], y);
end;

procedure TCvtTests.TestCvtI32I64_6;
var x: TArray<Integer>;
    y: TArray<Int64>;
begin
  x := TArray<Integer>.Create(1, 2, 3, 4, 5, 6);
  y := TArray<Int64>.Create(0, 0, 0, 0, 0, 0);

  cvt(PInteger(x), PInt64(y), Length(x));

  CheckEquals([1, 2, 3, 4, 5, 6], y);
end;

procedure TCvtTests.TestCvtI64F64_3;
var x: TArray<Int64>;
    y: TArray<Double>;
begin
  x := TArray<Int64>.Create(1, -1, Int64($100000000));
  y := TArray<Double>.Create(0, 0, 0);

  cvt(PInt64(x), PDouble(y), Length(x));

  CheckEquals([1, -1, Double($100000000)], y, dTol);
end;

procedure TCvtTests.TestCvtI64F64_4;
var x: TArray<Int64>;
    y: TArray<Double>;
begin
  x := TArray<Int64>.Create(1, -1, Int64($100000000), -Int64($100000000));
  y := TArray<Double>.Create(0, 0, 0, 0);

  cvt(PInt64(x), PDouble(y), Length(x));

  CheckEquals([1, -1, Double($100000000), -Double($100000000)], y, dTol);
end;

procedure TCvtTests.TestCvtI64F64_5;
var x: TArray<Int64>;
    y: TArray<Double>;
begin
  x := TArray<Int64>.Create(1, -1, Int64($100000000), -Int64($100000000), -5);
  y := TArray<Double>.Create(0, 0, 0, 0, 0);

  cvt(PInt64(x), PDouble(y), Length(x));

  CheckEquals([1, -1, Double($100000000), -Double($100000000), -5], y, dTol);
end;

procedure TCvtTests.TestCvtF32F64_2;
var x: TArray<Single>;
    y: TArray<Double>;
begin
  x := TArray<Single>.Create(1, 2);
  y := TArray<Double>.Create(0, 0);

  cvt(PSingle(x), PDouble(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
end;

procedure TCvtTests.TestCvtF32F64_4;
var x: TArray<Single>;
    y: TArray<Double>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4);
  y := TArray<Double>.Create(0, 0, 0, 0);

  cvt(PSingle(x), PDouble(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
  CheckEquals(3, y[2], stol);
  CheckEquals(4, y[3], stol);
end;

procedure TCvtTests.TestCvtF32F64_6;
var x: TArray<Single>;
    y: TArray<Double>;
begin
  x := TArray<Single>.Create(1, 2, 3, 4, 5, 6);
  y := TArray<Double>.Create(0, 0, 0, 0, 0, 0);

  cvt(PSingle(x), PDouble(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
  CheckEquals(3, y[2], stol);
  CheckEquals(4, y[3], stol);
  CheckEquals(5, y[4], stol);
  CheckEquals(6, y[5], stol);
end;

procedure TCvtTests.TestCvtF64F32_2;
var x: TArray<Double>;
    y: TArray<Single>;
begin
  x := TArray<Double>.Create(1, 2);
  y := TArray<Single>.Create(0, 0);

  cvt(PDouble(x), PSingle(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
end;

procedure TCvtTests.TestCvtF64F32_4;
var x: TArray<Double>;
    y: TArray<Single>;
begin
  x := TArray<Double>.Create(1, 2, 3, 4);
  y := TArray<Single>.Create(0, 0, 0, 0);

  cvt(PDouble(x), PSingle(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
  CheckEquals(3, y[2], stol);
  CheckEquals(4, y[3], stol);
end;

procedure TCvtTests.TestCvtF64F32_6;
var x: TArray<Double>;
    y: TArray<Single>;
begin
  x := TArray<Double>.Create(1, 2, 3, 4, 5, 6);
  y := TArray<Single>.Create(0, 0, 0, 0, 0, 0);

  cvt(PDouble(x), PSingle(y), Length(x));

  CheckEquals(1, y[0], stol);
  CheckEquals(2, y[1], stol);
  CheckEquals(3, y[2], stol);
  CheckEquals(4, y[3], stol);
  CheckEquals(5, y[4], stol);
  CheckEquals(6, y[5], stol);
end;

{$endregion}

{$region 'TByteSwappingTests'}

procedure TByteSwappingTests.SwapInPlace16_4;
var data: TArray<Word>;
begin
  data := TArray<Word>.Create($0102, $0203, $0304, $0405);
  bswap16(PByte(data), PByte(data), Length(data) * SizeOf(Word));

  CheckEquals($0201, data[0]);
  CheckEquals($0302, data[1]);
  CheckEquals($0403, data[2]);
  CheckEquals($0504, data[3]);
end;

procedure TByteSwappingTests.SwapInPlace16_5;
var data: TArray<Word>;
begin
  data := TArray<Word>.Create($0102, $0203, $0304, $0405, $0506);
  bswap16(PByte(data), PByte(data), Length(data) * SizeOf(Word));

  CheckEquals($0201, data[0]);
  CheckEquals($0302, data[1]);
  CheckEquals($0403, data[2]);
  CheckEquals($0504, data[3]);
  CheckEquals($0605, data[4]);
end;

procedure TByteSwappingTests.SwapInPlace32_4;
var data: TArray<Integer>;
begin
  data := TArray<Integer>.Create($01020304, $02030405, $03040506, $04050607);
  bswap32(PByte(data), PByte(data), Length(data) * SizeOf(Integer));

  CheckEquals($04030201, data[0]);
  CheckEquals($05040302, data[1]);
  CheckEquals($06050403, data[2]);
  CheckEquals($07060504, data[3]);
end;

procedure TByteSwappingTests.SwapInPlace64_2;
var data: TArray<Int64>;
begin
  data := TArray<Int64>.Create($0102030405060708, $0203040506070809);
  bswap64(PByte(data), PByte(data), Length(data) * SizeOf(Int64));

  CheckEquals($0807060504030201, data[0]);
  CheckEquals($0908070605040302, data[1]);
end;

{$endregion}

{$region 'TNormZeroTests'}

procedure TNormZeroTests.NormZeroF32_4;
var src, dst: TArray<Single>;
begin
  src := TArray<Single>.Create(0., 1., -0., -2);
  SetLength(dst, Length(src));

  NormalizeZero(PSingle(src), PSingle(dst), Length(src));

  CheckEquals(src, dst, sTol);
  CheckEquals(0, PUInt32(PByte(dst) + 8)^);
end;

procedure TNormZeroTests.NormZeroF32_5;
var src, dst: TArray<Single>;
begin
  src := TArray<Single>.Create(0., 1., -0., -2, -0.0);
  SetLength(dst, Length(src));

  NormalizeZero(PSingle(src), PSingle(dst), Length(src));

  CheckEquals(src, dst, sTol);
  CheckEquals(0, PUInt32(PByte(dst) + 8)^);
  CheckEquals(0, PUInt32(PByte(dst) + 16)^);
end;

procedure TNormZeroTests.NormZeroF64_4;
var src, dst: TArray<Double>;
begin
  src := TArray<Double>.Create(0., 1., -0., -2);
  SetLength(dst, Length(src));

  NormalizeZero(PDouble(src), PDouble(dst), Length(src));

  CheckEquals(src, dst, dTol);
  CheckEquals(0, PUInt64(PByte(dst) + 16)^);
end;

procedure TNormZeroTests.NormZeroF64_5;
var src, dst: TArray<Double>;
begin
  src := TArray<Double>.Create(0., 1., -0., -2, -0.0);
  SetLength(dst, Length(src));

  NormalizeZero(PDouble(src), PDouble(dst), Length(src));

  CheckEquals(src, dst, dTol);
  CheckEquals(0, PUInt64(PByte(dst) + 16)^);
  CheckEquals(0, PUInt64(PByte(dst) + 32)^);
end;

{$endregion}

initialization

  RegisterTest(TCvtTests.Suite);
  RegisterTest(TClipTests.Suite);
  RegisterTest(TByteSwappingTests.Suite);
  RegisterTest(TNormZeroTests.Suite);

end.
