unit panda.ImgProc.Tests.CSCvt;

interface

uses
    TestFramework
  , Math
  , SysUtils
  , panda.Intfs
  , panda.Arrays
  , panda.ArrManip
  , panda.ImgProc.Types
  , panda.ImgProc.CSCvt
  , panda.ImgProc.Images
  , panda.Tests.NDATestCase
  ;

{$I AsmDefs.inc}

type
  TIntensityConversionTests = class(TNDATestCase)
  protected
    procedure CheckCountsAndAlignment(aConvert: TCSCvtProc; aSrcSize, aDstSize: Integer);
  published
    procedure EmptyConversions;
    procedure SwitchByteRGBChannels;
    procedure SwitchByteRGBChannels_Empty;
    procedure SwitchByteRGBChannels_CountsAndAlignment;
    procedure SwitchByteRGBChannels_PageBoundary;
    procedure UI8ToF64;
    procedure UI16ToF64;
    procedure UI8ToUI16;
    procedure UI16ToUI8;
    procedure UI16ToF32;
    procedure UI8ToF64_CountsAndAlignment;
    procedure UI16ToF64_CountsAndAlignment;
    procedure UI8ToUI16_CountsAndAlignment;
    procedure UI16ToUI8_CountsAndAlignment;
    procedure UI16ToF32_CountsAndAlignment;
    procedure IntegerRounding;
    procedure NormalizedRounding;
  end;

  TCSCvtTests = class(TNDATestCase)
  protected const
    sTol = 1e-6;
    cHSVTol = 1e-1;//3;
  published
    procedure TestRGB24ToUI8_2;
    procedure TestRGB24ToUI8_4;
    procedure TestRGB24ToF32_2;
    procedure TestRGB24ToF32_4;
    procedure TestUI8ToRGB24_16;
    procedure TestUI8ToRGB24_18;
    procedure TestUI8ToF32_8;
    procedure TestUI8ToF32_10;
    procedure TestF32ToUI8_3;
    procedure TestF32ToUI8_8;
    procedure TestF32ToUI8_10;
    procedure TestF32ToUI8_Counts;
    procedure TestF32ToUI8_Saturation;
    procedure TestF32ToUI8_Rounding;
    procedure TestF32ToUI8_SinglePrecision;
    procedure TestF32ToUI16_3;
    procedure TestF32ToUI16_8;
    procedure TestF32ToUI16_10;
    procedure TestF32ToUI16_Counts;
    procedure TestF32ToUI16_Saturation;
    procedure TestF32ToUI16_Rounding;
    procedure TestF32ToUI16_SinglePrecision;
    procedure TestF64ToUI8_3;
    procedure TestF64ToUI8_8;
    procedure TestF64ToUI8_10;
    procedure TestF64ToUI8_Counts;
    procedure TestF64ToUI8_Saturation;
    procedure TestF64ToUI8_Rounding;
    procedure TestF64ToUI16_3;
    procedure TestF64ToUI16_8;
    procedure TestF64ToUI16_10;
    procedure TestF64ToUI16_Counts;
    procedure TestF64ToUI16_Saturation;
    procedure TestF64ToUI16_Rounding;

    procedure TestInterleaveUI8C3_8;
    procedure TestInterleaveUI8C3_10;

    procedure TestRGB24ToHue;
    procedure TestRGB24ToHSV_RndSample;
  {$if defined(ASMx64)}
    procedure RGB24Sep16;
    procedure GetMaxRngUI8;

    procedure TestHueV16_Red;
    procedure TestHueV16_Yellow;
    procedure TestHueV16_Green;
    procedure TestHueV16_Cyan;
    procedure TestHueV16_Blue;
    procedure TestHueV16_Magenta;
    procedure TestHueV16_White;
    procedure TestHueV16_Black;
    procedure TestHueV16_R200G100B0;
    procedure TestHueV16_R0G200B100;
    procedure TestHueV16_R100G0B200;
    procedure TestHueV16;

    procedure TestSV16;
    procedure TestSV16_V0;
    procedure TestSV16_R239G223B46;
  {$endif}

    procedure CvtHSV2RGB_Red;
    procedure CvtHSV2RGB_Yellow;
    procedure CvtHSV2RGB_Green;
    procedure CvtHSV2RGB_Cyan;
    procedure CvtHSV2RGB_Blue;
    procedure CvtHSV2RGB_Magenta;
    procedure CvtHSV2RGB_H360;
    procedure CvtHSV2RGB_YellowPlus360;

    procedure CvtHSV2RGB24;

    procedure SepRGB24ToBGR_3;
    procedure SepRGB24ToBGR_4;
    procedure SepRGB24ToBGR_5;

    procedure SepRGB24ToBGR_F32_3;
    procedure SepRGB24ToBGR_F32_4;
    procedure SepRGB24ToBGR_F32_5;

    procedure InterleaveBGRToRGB24_F32_3;
    procedure InterleaveBGRToRGB24_F32_4;
    procedure InterleaveBGRToRGB24_F32_5;
  end;

implementation

uses
    Windows
  ;

procedure HSV(R, G, B: Integer; out H, S, V: Single);
var mi, ma, rng: Integer;
begin
  mi := Min(R, Min(G, B));
  ma := Max(R, Max(G, B));
  rng := ma - mi;

  V := ma/255;

  if ma = 0 then
    S := 0
  else
    S := rng/ma;

  if rng = 0 then
    H := 0
  else begin
    if ma = R then begin
      H := 60 * (G - B) / rng;
      if H < 0 then H := H + 360;
    end else
    if ma = G then
      H := 120 + (60 * (B - R)) / rng
    else
      H := 240 + (60 * (R - G)) / rng;
  end;
end;

function Hue(R, G, B: Integer): Single; inline;
var s, v: Single;
begin
  HSV(R, G, B, Result, s, v);
end;

function RGBChannelArray(R, G, B: Byte; aCount: Integer = 16): TArray<Byte>;
var I: Integer;
begin
  SetLength(Result, 3*aCount);
  for I := 0 to aCount- 1 do begin
    Result[I] := B;
    Result[aCount + I] := G;
    Result[2*aCount + I] := R;
  end;
end;

function AppendMaRng(const aChannels: TArray<Byte>): TArray<Byte>;
var I, count, r, g, b, mi, ma: Integer;
begin
  Assert(Length(aChannels) mod 3 = 0);

  count := Length(aChannels) div 3;
  SetLength(Result, 5 * count);
  Move(aChannels[0], Result[0], Length(aChannels));
  for I := 0 to count - 1 do begin
    b := Result[I];
    g := Result[count + I];
    r := Result[2*count + I];

    mi := Min(r, Min(g, b));
    ma := Max(r, Max(g, b));

    Result[3*count + I] := ma;
    Result[4*count + I] := ma - mi;
  end;
end;

function SeparateRGBChannels(const aClrs: TArray<TRGB24>): TArray<Byte>;
var I, count: Integer;
begin
  count := Length(aClrs);
  SetLength(Result, 3*count);
  for I := 0 to count - 1 do with aClrs[I] do begin
    Result[I] := B;
    Result[count + I] := G;
    Result[2*count + I] := R;
  end;
end;

procedure TIntensityConversionTests.EmptyConversions;
var actual, expected: array [0..15] of Byte;
begin
  FillChar(actual, SizeOf(actual), $A5);
  expected := actual;

  cscvtUI8ToF64(nil, @actual[0], 0);
  cscvtUI16ToF64(nil, @actual[0], 0);
  cscvtUI8ToUI16(nil, @actual[0], 0);
  cscvtUI16ToUI8(nil, @actual[0], 0);
  cscvtUI16ToF32(nil, @actual[0], 0);
  cscvtUI8ToF64(nil, nil, 0);
  cscvtUI16ToF64(nil, nil, 0);
  cscvtUI8ToUI16(nil, nil, 0);
  cscvtUI16ToUI8(nil, nil, 0);
  cscvtUI16ToF32(nil, nil, 0);
  _switchChannelsUI8C3(nil, @actual[0], 0);

  CheckTrue(CompareMem(@expected[0], @actual[0], SizeOf(actual)));
end;

procedure TIntensityConversionTests.SwitchByteRGBChannels;
const source: array [0..8] of Byte = (1, 2, 3, 10, 20, 30, 100, 150, 200);
      expected: array [0..8] of Byte = (3, 2, 1, 30, 20, 10, 200, 150, 100);
var actual: array [0..8] of Byte;
begin
  _switchChannelsUI8C3(@source[0], @actual[0], 3);

  CheckTrue(CompareMem(@expected[0], @actual[0], SizeOf(actual)));
  CheckEquals(1, source[0]);
  CheckEquals(200, source[8]);
end;

procedure TIntensityConversionTests.SwitchByteRGBChannels_Empty;
begin
  _switchChannelsUI8C3(nil, nil, 0);
end;

procedure TIntensityConversionTests.SwitchByteRGBChannels_CountsAndAlignment;
var source, original, actual, expected: TArray<Byte>;
    srcOffset, dstOffset, count, I: Integer;
    msg: String;
begin
  SetLength(source, 32 + 3 * 257);
  SetLength(actual, 48 + 3 * 257);
  SetLength(expected, Length(actual));
  srcOffset := 0;
  while srcOffset < 16 do begin
    FillChar(source[0], Length(source), $A5);
    I := 0;
    while I < 3 * 257 do begin
      source[srcOffset + I] := (I * 73 + 19) mod 256;
      Inc(I);
    end;
    source[srcOffset] := 0;
    source[srcOffset + 1] := 255;
    original := Copy(source);

    dstOffset := 16;
    while dstOffset < 32 do begin
      count := 0;
      while count <= 257 do begin
        FillChar(actual[0], Length(actual), $A5);
        FillChar(expected[0], Length(expected), $A5);
        I := 0;
        while I < count do begin
          expected[dstOffset + 3 * I] := source[srcOffset + 3 * I + 2];
          expected[dstOffset + 3 * I + 1] := source[srcOffset + 3 * I + 1];
          expected[dstOffset + 3 * I + 2] := source[srcOffset + 3 * I];
          Inc(I);
        end;

        _switchChannelsUI8C3(@source[srcOffset], @actual[dstOffset], count);

        msg := Format('Count %d, source offset %d, destination offset %d',
          [count, srcOffset, dstOffset]);
        CheckTrue(CompareMem(Pointer(expected), Pointer(actual), Length(actual)), msg);
        CheckTrue(CompareMem(Pointer(original), Pointer(source), Length(source)), msg);

        if count = 33 then
          count := 257
        else
          Inc(count);
      end;
      Inc(dstOffset);
    end;
    Inc(srcOffset);
  end;
end;

procedure TIntensityConversionTests.SwitchByteRGBChannels_PageBoundary;
var info: TSystemInfo;

  procedure CheckBoundary(aCount: Integer);
  var srcBase, dstBase, src, dst: PByte;
      oldProtect: DWORD;
      original: array [0..14] of Byte;
      I: Integer;
  begin
    srcBase := VirtualAlloc(nil, 2 * info.dwPageSize, MEM_RESERVE or MEM_COMMIT, PAGE_READWRITE);
    CheckTrue(srcBase <> nil);
    try
      dstBase := VirtualAlloc(nil, 2 * info.dwPageSize, MEM_RESERVE or MEM_COMMIT, PAGE_READWRITE);
      CheckTrue(dstBase <> nil);
      try
        CheckTrue(VirtualProtect(srcBase + info.dwPageSize, info.dwPageSize, PAGE_NOACCESS, oldProtect));
        CheckTrue(VirtualProtect(dstBase + info.dwPageSize, info.dwPageSize, PAGE_NOACCESS, oldProtect));
        src := srcBase + info.dwPageSize - 3 * aCount;
        dst := dstBase + info.dwPageSize - 3 * aCount;
        I := 0;
        while I < 3 * aCount do begin
          original[I] := (I * 17) mod 256;
          src[I] := original[I];
          Inc(I);
        end;
        FillChar(dst^, 3 * aCount, $A5);

        _switchChannelsUI8C3(src, dst, aCount);

        CheckTrue(CompareMem(@original[0], src, 3 * aCount));
        I := 0;
        while I < aCount do begin
          CheckEquals(original[3 * I + 2], dst[3 * I]);
          CheckEquals(original[3 * I + 1], dst[3 * I + 1]);
          CheckEquals(original[3 * I], dst[3 * I + 2]);
          Inc(I);
        end;
      finally
        VirtualFree(dstBase, 0, MEM_RELEASE);
      end;
    finally
      VirtualFree(srcBase, 0, MEM_RELEASE);
    end;
  end;

begin
  GetSystemInfo(info);

  CheckBoundary(4);

  CheckBoundary(5);
end;

procedure TIntensityConversionTests.UI8ToF64;
var source: TArray<Byte>;
    expected, actual: TArray<Double>;
    I: Integer;
    v: Double;
begin
  SetLength(source, 256);
  I := 0;
  while I < Length(source) do begin
    source[I] := I;
    Inc(I);
  end;
  SetLength(expected, Length(source));
  SetLength(actual, Length(source));
  I := 0;
  while I < Length(source) do begin
    v := source[I];
    v := v / 255;
    expected[I] := v;
    Inc(I);
  end;

  cscvtUI8ToF64(PByte(source), PByte(actual), Length(source));

  I := 0;
  while I < Length(actual) do begin
    CheckTrue(Abs(PInt64(@expected[I])^ - PInt64(@actual[I])^) <= 1);
    Inc(I);
  end;
  CheckEquals(0.0, actual[0], 0.0);
  CheckEquals(1.0, actual[High(actual)], 0.0);
end;

procedure TIntensityConversionTests.UI16ToF64;
var source: TArray<Word>;
    expected, actual: TArray<Double>;
    I: Integer;
    v: Double;
begin
  SetLength(source, 65536);
  I := 0;
  while I < Length(source) do begin
    source[I] := I;
    Inc(I);
  end;
  SetLength(expected, Length(source));
  SetLength(actual, Length(source));
  I := 0;
  while I < Length(source) do begin
    v := source[I];
    v := v / 65535;
    expected[I] := v;
    Inc(I);
  end;

  cscvtUI16ToF64(PByte(source), PByte(actual), Length(source));

  I := 0;
  while I < Length(actual) do begin
    CheckTrue(Abs(PInt64(@expected[I])^ - PInt64(@actual[I])^) <= 1);
    Inc(I);
  end;
  CheckEquals(0.0, actual[0], 0.0);
  CheckEquals(1.0, actual[High(actual)], 0.0);
end;

procedure TIntensityConversionTests.UI8ToUI16;
var source: TArray<Byte>;
    expected, actual: TArray<Word>;
    I: Integer;
begin
  SetLength(source, 256);
  I := 0;
  while I < Length(source) do begin
    source[I] := I;
    Inc(I);
  end;
  SetLength(expected, Length(source));
  SetLength(actual, Length(source));
  I := 0;
  while I < Length(source) do begin
    expected[I] := 257 * source[I];
    Inc(I);
  end;

  cscvtUI8ToUI16(PByte(source), PByte(actual), Length(source));

  CheckTrue(CompareMem(Pointer(expected), Pointer(actual), Length(actual) * SizeOf(Word)));
end;

procedure TIntensityConversionTests.UI16ToUI8;
var source: TArray<Word>;
    expected, actual: TArray<Byte>;
    I: Integer;
    v: Double;
begin
  SetLength(source, 65536);
  I := 0;
  while I < Length(source) do begin
    source[I] := I;
    Inc(I);
  end;
  SetLength(expected, Length(source));
  SetLength(actual, Length(source));
  I := 0;
  while I < Length(source) do begin
    v := source[I] / 257;
    expected[I] := Round(v);
    Inc(I);
  end;

  cscvtUI16ToUI8(PByte(source), PByte(actual), Length(source));

  CheckTrue(CompareMem(Pointer(expected), Pointer(actual), Length(actual) * SizeOf(Byte)));
end;

procedure TIntensityConversionTests.UI16ToF32;
var source: TArray<Word>;
    expected, actual: TArray<Single>;
    I: Integer;
    v: Double;
begin
  SetLength(source, 65536);
  I := 0;
  while I < Length(source) do begin
    source[I] := I;
    Inc(I);
  end;
  SetLength(expected, Length(source));
  SetLength(actual, Length(source));
  I := 0;
  while I < Length(source) do begin
    v := source[I];
    v := v / 65535;
    expected[I] := v;
    Inc(I);
  end;

  cscvtUI16ToF32(PByte(source), PByte(actual), Length(source));

  CheckTrue(CompareMem(Pointer(expected), Pointer(actual), Length(actual) * SizeOf(Single)));
end;

procedure TIntensityConversionTests.CheckCountsAndAlignment(aConvert: TCSCvtProc;
  aSrcSize, aDstSize: Integer);
var src, original, dst: TArray<Byte>;
    offset, count, I, value, dstOffset: Integer;
    v: Double;
    f: Single;
begin
  SetLength(src, 16 + 17 * aSrcSize);
  SetLength(original, Length(src));
  SetLength(dst, 32 + 17 * aDstSize);
  offset := 0;
  while offset < 16 do begin
    FillChar(src[0], Length(src), $A5);
    I := 0;
    while I < 17 do begin
      if aSrcSize = 1 then
        src[offset + I] := (I * 17) mod 256
      else
        PWord(@src[offset + I * aSrcSize])^ := (I * 4001) mod 65536;
      Inc(I);
    end;
    src[offset] := 0;
    if aSrcSize = 1 then
      src[offset + 16] := 255
    else
      PWord(@src[offset + 16 * aSrcSize])^ := 65535;
    Move(src[0], original[0], Length(src));
    dstOffset := 16 - offset;
    count := 0;
    while count <= 17 do begin
      FillChar(dst[0], Length(dst), $A5);

      aConvert(@src[offset], @dst[dstOffset], count);

      CheckTrue(CompareMem(@src[0], @original[0], Length(src)));
      I := 0;
      while I < dstOffset do begin
        CheckEquals($A5, dst[I]);
        Inc(I);
      end;
      I := dstOffset + count * aDstSize;
      while I < Length(dst) do begin
        CheckEquals($A5, dst[I]);
        Inc(I);
      end;
      I := 0;
      while I < count do begin
        if aSrcSize = 1 then
          value := src[offset + I]
        else
          value := PWord(@src[offset + I * aSrcSize])^;
        case aDstSize of
          1:
            CheckEquals(Round(value / 257), dst[dstOffset + I]);
          2:
            CheckEquals(257 * value, PWord(@dst[dstOffset + 2 * I])^);
          4: begin
            v := value / 65535;
            f := v;
            CheckEquals(f, PSingle(@dst[dstOffset + 4 * I])^, 0.0);
          end;
          8: begin
            if aSrcSize = 1 then
              v := value / 255
            else
              v := value / 65535;
            CheckTrue(Abs(PInt64(@v)^ - PInt64(@dst[dstOffset + 8 * I])^) <= 1);
          end;
        end;
        Inc(I);
      end;
      Inc(count);
    end;
    Inc(offset);
  end;
end;

procedure TIntensityConversionTests.UI8ToF64_CountsAndAlignment;
begin
  CheckCountsAndAlignment(cscvtUI8ToF64, 1, 8);
end;

procedure TIntensityConversionTests.UI16ToF64_CountsAndAlignment;
begin
  CheckCountsAndAlignment(cscvtUI16ToF64, 2, 8);
end;

procedure TIntensityConversionTests.UI8ToUI16_CountsAndAlignment;
begin
  CheckCountsAndAlignment(cscvtUI8ToUI16, 1, 2);
end;

procedure TIntensityConversionTests.UI16ToUI8_CountsAndAlignment;
begin
  CheckCountsAndAlignment(cscvtUI16ToUI8, 2, 1);
end;

procedure TIntensityConversionTests.UI16ToF32_CountsAndAlignment;
begin
  CheckCountsAndAlignment(cscvtUI16ToF32, 2, 4);
end;

{$WARN SYMBOL_PLATFORM OFF} // Win32 SetRoundMode does not set the SSE mode
procedure TIntensityConversionTests.IntegerRounding;
const s: Double = 255/65535;
      values: array [0..16] of Word = (0, 1, 128, 129, 256, 257, 258, 514,
        32767, 32768, 65021, 65278, 65534, 65535, 257, 65535, 65535);
var src8: array [0..16] of Byte;
    dst8: array [0..16] of Byte;
    dst16: array [0..16] of Word;
    oldMode: TRoundingMode;
    oldSSEMode: TSSERoundingMode;
    mode, count, I, expected: Integer;
    v: Double;
begin
  I := 0;
  while I < Length(src8) do begin
    src8[I] := (I * 17) mod 256;
    Inc(I);
  end;
  src8[16] := 255;
  oldMode := GetRoundMode;
  oldSSEMode := GetSSERoundMode;
  try
    mode := Ord(Low(TRoundingMode));
    while mode <= Ord(High(TRoundingMode)) do begin
      SetRoundMode(TRoundingMode(mode));
      SetSSERoundMode(TSSERoundingMode(mode));
      count := 1;
      while count <= Length(values) do begin

        cscvtUI8ToUI16(@src8[0], @dst16[0], count);
        cscvtUI16ToUI8(@values[0], @dst8[0], count);

        I := 0;
        while I < count do begin
          CheckEquals(257 * src8[I], dst16[I]);
          v := s * values[I];
          if v > 255 then
            v := 255;
          expected := Round(v);
          CheckEquals(expected, dst8[I]);
          Inc(I);
        end;
        CheckEquals(0, dst8[0]);
        if count = Length(values) then
          CheckEquals(255, dst8[16]);
        Inc(count);
      end;
      Inc(mode);
    end;
  finally
    SetRoundMode(oldMode);
    SetSSERoundMode(oldSSEMode);
  end;
end;

procedure TIntensityConversionTests.NormalizedRounding;
const s8: Double = 1/255;
      s16: Double = 1/65535;
      values8: array [0..8] of Byte = (0, 1, 2, 127, 128, 254, 255, 17, 255);
      values16: array [0..8] of Word = (0, 1, 2, 32767, 32768, 65534, 65535, 257, 65535);
var dst8, dst16: array [0..8] of Double;
    dst32: array [0..8] of Single;
    oldMode: TRoundingMode;
    oldSSEMode: TSSERoundingMode;
    mode, count, I: Integer;
    v: Double;
    f: Single;
begin
  oldMode := GetRoundMode;
  oldSSEMode := GetSSERoundMode;
  try
    mode := Ord(Low(TRoundingMode));
    while mode <= Ord(High(TRoundingMode)) do begin
      SetRoundMode(TRoundingMode(mode));
      SetSSERoundMode(TSSERoundingMode(mode));
      count := 1;
      while count <= Length(values8) do begin

        cscvtUI8ToF64(@values8[0], @dst8[0], count);
        cscvtUI16ToF64(@values16[0], @dst16[0], count);
        cscvtUI16ToF32(@values16[0], @dst32[0], count);

        I := 0;
        while I < count do begin
          v := s8 * values8[I];
          CheckEquals(v, dst8[I], 0.0);
          v := s16 * values16[I];
          CheckEquals(v, dst16[I], 0.0);
          f := v;
          CheckEquals(f, dst32[I], 0.0);
          Inc(I);
        end;
        Inc(count);
      end;
      Inc(mode);
    end;
  finally
    SetRoundMode(oldMode);
    SetSSERoundMode(oldSSEMode);
  end;
end;
{$WARN SYMBOL_PLATFORM ON}

{$region 'TCSCvtTests'}

procedure TCSCvtTests.TestRGB24ToUI8_2;
var src: TArray<TRGB24>;
    dst: TArray<Byte>;
    I: Integer;
begin
  src := TArray<TRGB24>.Create(RGB24(1, 2, 3), RGB24(4, 5, 6));
  SetLength(dst, Length(src));

  cscvtRGB24ToUI8(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(0.299 * src[I].R + 0.587 * src[I].G + 0.114 * src[I].B), dst[I]);
end;

procedure TCSCvtTests.TestRGB24ToUI8_4;
var src: TArray<TRGB24>;
    dst: TArray<Byte>;
    I: Integer;
begin
  src := TArray<TRGB24>.Create(RGB24(1, 2, 3), RGB24(4, 5, 6), RGB24(7, 8, 9), RGB24(10, 11, 12));
  SetLength(dst, Length(src));

  cscvtRGB24ToUI8(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(0.299 * src[I].R + 0.587 * src[I].G + 0.114 * src[I].B), dst[I]);
end;

procedure TCSCvtTests.TestRGB24ToF32_2;
var src: TArray<TRGB24>;
    dst: TArray<Single>;
    I: Integer;
begin
  src := TArray<TRGB24>.Create(RGB24(1, 2, 3), RGB24(4, 5, 6));
  SetLength(dst, Length(src));

  cscvtRGB24ToF32(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals((0.299 * src[I].R + 0.587 * src[I].G + 0.114 * src[I].B) / 255, dst[I], sTol);
end;

procedure TCSCvtTests.TestRGB24ToF32_4;
var src: TArray<TRGB24>;
    dst: TArray<Single>;
    I: Integer;
begin
  src := TArray<TRGB24>.Create(RGB24(1, 2, 3), RGB24(4, 5, 6), RGB24(7, 8, 9), RGB24(10, 11, 12));
  SetLength(dst, Length(src));

  cscvtRGB24ToF32(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals((0.299 * src[I].R + 0.587 * src[I].G + 0.114 * src[I].B) / 255, dst[I], sTol);
end;

procedure TCSCvtTests.TestUI8ToRGB24_16;
var src: TArray<Byte>;
    dst: TArray<TRGB24>;
    I: Integer;
begin
  src := TArray<Byte>.Create(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15);
  SetLength(dst, Length(src));

  cscvtUI8ToRGB24(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do begin
    CheckEquals(I, dst[I].R);
    CheckEquals(I, dst[I].G);
    CheckEquals(I, dst[I].B);
  end;
end;

procedure TCSCvtTests.TestUI8ToRGB24_18;
var src: TArray<Byte>;
    dst: TArray<TRGB24>;
    I: Integer;
begin
  src := TArray<Byte>.Create(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17);
  SetLength(dst, Length(src));

  cscvtUI8ToRGB24(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do begin
    CheckEquals(I, dst[I].R);
    CheckEquals(I, dst[I].G);
    CheckEquals(I, dst[I].B);
  end;
end;

procedure TCSCvtTests.TestUI8ToF32_8;
var src: TArray<Byte>;
    dst: TArray<Single>;
    I: Integer;
begin
  src := TArray<Byte>.Create(0, 1, 2, 3, 4, 5, 6, 7);
  SetLength(dst, Length(src));

  cscvtUI8ToF32(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(I/255, dst[I], sTol);
end;

procedure TCSCvtTests.TestUI8ToF32_10;
var src: TArray<Byte>;
    dst: TArray<Single>;
    I: Integer;
begin
  src := TArray<Byte>.Create(0, 1, 2, 3, 4, 5, 6, 7, 8, 9);
  SetLength(dst, Length(src));

  cscvtUI8ToF32(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(I/255, dst[I], sTol);
end;

procedure TCSCvtTests.TestF32ToUI8_3;
var src: TArray<Single>;
    dst: TArray<Byte>;
    I: Integer;
begin
  src := TArray<Single>.Create(-1, 0.5, 2);
  SetLength(dst, Length(src));

  cscvtF32ToUI8(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(255, 255*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF32ToUI8_8;
var src: TArray<Single>;
    dst: TArray<Byte>;
    I: Integer;
begin
  src := TArray<Single>.Create(-1, 0, 0.5, 1, 2, 1, 0.5, 0);
  SetLength(dst, Length(src));

  cscvtF32ToUI8(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(255, 255*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF32ToUI8_10;
var src: TArray<Single>;
    dst: TArray<Byte>;
    I: Integer;
begin
  src := TArray<Single>.Create(-1, 0, 0.5, 1, 2, 1, 0.5, 0, 0.5, 4);
  SetLength(dst, Length(src));

  cscvtF32ToUI8(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(255, 255*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF32ToUI16_3;
var src: TArray<Single>;
    dst: TArray<Word>;
    I: Integer;
begin
  src := TArray<Single>.Create(-1, 0.5, 2);
  SetLength(dst, Length(src));

  cscvtF32ToUI16(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(65535, 65535*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF32ToUI16_8;
var src: TArray<Single>;
    dst: TArray<Word>;
    I: Integer;
begin
  src := TArray<Single>.Create(-1, 0, 0.5, 1, 2, 1, 0.5, 0);
  SetLength(dst, Length(src));

  cscvtF32ToUI16(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(65535, 65535*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF32ToUI16_10;
var src: TArray<Single>;
    dst: TArray<Word>;
    I: Integer;
begin
  src := TArray<Single>.Create(-1, 0, 0.5, 1, 2, 1, 0.5, 0, 0.5, 4);
  SetLength(dst, Length(src));

  cscvtF32ToUI16(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(65535, 65535*src[I]))), dst[I]);
end;

function F32ToUI8Expected(aValue: Single): Byte;
{$if defined(ASMx86) or defined(CPUX64)}
var scaled: Single;
{$endif}
begin
  if aValue >= 1 then
    Exit(255);
  if aValue <= 0 then
    Exit(0);

{$if defined(ASMx86) or defined(CPUX64)}
  scaled := 255 * aValue;
  Result := Round(scaled);
{$else}
  Result := Round(255 * aValue);
{$endif}
end;

procedure TCSCvtTests.TestF32ToUI8_Counts;
var src: TArray<Single>;
    dst: TArray<Byte>;
    count, I: Integer;
begin
  src := TArray<Single>.Create(-1, 0, 0.1, 0.25, 0.3, 0.5, 0.75, 0.9,
    1, 2, 0.125, 0.375, 0.625, 0.875, 0.2, 0.4, 0.6);

  cscvtF32ToUI8(nil, nil, 0);

  count := 0;
  while count <= Length(src) do begin
    SetLength(dst, count + 2);
    FillChar(dst[0], SizeOf(Byte) * Length(dst), $A5);

    cscvtF32ToUI8(PByte(src), PByte(@dst[1]), count);

    CheckEquals($A5, dst[0]);
    CheckEquals($A5, dst[count + 1]);
    I := 0;
    while I < count do begin
      CheckEquals(F32ToUI8Expected(src[I]), dst[I + 1]);
      Inc(I);
    end;
    Inc(count);
  end;
end;

procedure TCSCvtTests.TestF32ToUI8_Saturation;
var src: TArray<Single>;
    dst: TArray<Byte>;
    I: Integer;
const expected: array [0..16] of Byte = (0, 0, 0, 0, 0, 255, 255, 255,
  255, 0, 255, 255, 0, 255, 0, 255, 0);
begin
  src := TArray<Single>.Create(NegInfinity, -1e30, -1, 0, 1e-30, 1, 2, 1e30,
    Infinity, NegInfinity, Infinity, 1e30, -1e30, Infinity, NegInfinity, Infinity,
    NegInfinity);
  SetLength(dst, Length(src));

  cscvtF32ToUI8(PByte(src), PByte(dst), Length(src));

  I := 0;
  while I < Length(dst) do begin
    CheckEquals(expected[I], dst[I]);
    Inc(I);
  end;
end;

{$WARN SYMBOL_PLATFORM OFF} // Win32 SetRoundMode only changes x87, not SSE
procedure TCSCvtTests.TestF32ToUI8_Rounding;
var src: TArray<Single>;
    dst: TArray<Byte>;
    oldMode: TRoundingMode;
    oldSSEMode: TSSERoundingMode;
    modeIdx, count, I: Integer;
begin
  src := TArray<Single>.Create(0.5 - 1e-7, 0.5, 0.5 + 1e-7, 0.25, 0.3,
    0.75, 0.1, 0.9, 0.5 - 1e-7, 0.5, 0.5 + 1e-7, 0.25, 0.3, 0.75, 0.1, 0.9,
    0.5);
  SetLength(dst, Length(src));
  oldMode := GetRoundMode;
  oldSSEMode := GetSSERoundMode;
  try
    modeIdx := Ord(Low(TRoundingMode));
    while modeIdx <= Ord(High(TRoundingMode)) do begin
      SetRoundMode(TRoundingMode(modeIdx));
      SetSSERoundMode(TSSERoundingMode(modeIdx));
      count := 1;
      while count <= Length(src) do begin

        cscvtF32ToUI8(PByte(src), PByte(dst), count);

        I := 0;
        while I < count do begin
          CheckEquals(F32ToUI8Expected(src[I]), dst[I]);
          Inc(I);
        end;
        Inc(count);
      end;
      Inc(modeIdx);
    end;
  finally
    SetRoundMode(oldMode);
    SetSSERoundMode(oldSSEMode);
  end;
end;

procedure TCSCvtTests.TestF32ToUI8_SinglePrecision;
var src: TArray<Single>;
    dst: TArray<Byte>;
    oldMode: TRoundingMode;
    oldSSEMode: TSSERoundingMode;
    I: Integer;
{$if defined(ASMx86) or defined(CPUX64)}
const expected = 76;
{$else}
const expected = 77;
{$endif}
begin
  src := TArray<Single>.Create(0.3, 0.3, 0.3, 0.3, 0.3, 0.3, 0.3, 0.3, 0.3);
  SetLength(dst, Length(src));
  oldMode := SetRoundMode(rmNearest);
  oldSSEMode := SetSSERoundMode(rmNearest);
  try
    cscvtF32ToUI8(PByte(src), PByte(dst), Length(src));

    I := 0;
    while I < Length(dst) do begin
      CheckEquals(expected, dst[I]);
      Inc(I);
    end;
  finally
    SetRoundMode(oldMode);
    SetSSERoundMode(oldSSEMode);
  end;
end;
{$WARN SYMBOL_PLATFORM ON}

function F32ToUI16Expected(aValue: Single): Word;
{$if defined(ASMx86) or defined(CPUX64)}
var scaled: Single;
{$endif}
begin
  if aValue >= 1 then
    Exit(65535);
  if aValue <= 0 then
    Exit(0);

{$if defined(ASMx86) or defined(CPUX64)}
  scaled := 65535 * aValue;
  Result := Round(scaled);
{$else}
  Result := Round(65535 * aValue);
{$endif}
end;

procedure TCSCvtTests.TestF32ToUI16_Counts;
var src: TArray<Single>;
    dst: TArray<Word>;
    count, I: Integer;
begin
  src := TArray<Single>.Create(-1, 0, 0.1, 0.25, 0.3, 0.5, 0.75, 0.9,
    1, 2, 0.125, 0.375, 0.625, 0.875, 0.2, 0.4, 0.6);

  cscvtF32ToUI16(nil, nil, 0);

  count := 0;
  while count <= Length(src) do begin
    SetLength(dst, count + 2);
    FillChar(dst[0], SizeOf(Word) * Length(dst), $A5);

    cscvtF32ToUI16(PByte(src), PByte(@dst[1]), count);

    CheckEquals($A5A5, dst[0]);
    CheckEquals($A5A5, dst[count + 1]);
    I := 0;
    while I < count do begin
      CheckEquals(F32ToUI16Expected(src[I]), dst[I + 1]);
      Inc(I);
    end;
    Inc(count);
  end;
end;

procedure TCSCvtTests.TestF32ToUI16_Saturation;
var src: TArray<Single>;
    dst: TArray<Word>;
    I: Integer;
const expected: array [0..16] of Word = (0, 0, 0, 0, 0, 65535, 65535, 65535,
  65535, 0, 65535, 65535, 0, 65535, 0, 65535, 0);
begin
  src := TArray<Single>.Create(NegInfinity, -1e30, -1, 0, 1e-30, 1, 2, 1e30,
    Infinity, NegInfinity, Infinity, 1e30, -1e30, Infinity, NegInfinity, Infinity,
    NegInfinity);
  SetLength(dst, Length(src));

  cscvtF32ToUI16(PByte(src), PByte(dst), Length(src));

  I := 0;
  while I < Length(dst) do begin
    CheckEquals(expected[I], dst[I]);
    Inc(I);
  end;
end;

{$WARN SYMBOL_PLATFORM OFF} // Win32 SetRoundMode only changes x87, not SSE
procedure TCSCvtTests.TestF32ToUI16_Rounding;
var src: TArray<Single>;
    dst: TArray<Word>;
    oldMode: TRoundingMode;
    oldSSEMode: TSSERoundingMode;
    modeIdx, count, I: Integer;
begin
  src := TArray<Single>.Create(0.5 - 1e-7, 0.5, 0.5 + 1e-7, 0.25, 0.3,
    0.75, 0.1, 0.9, 0.5 - 1e-7, 0.5, 0.5 + 1e-7, 0.25, 0.3, 0.75, 0.1, 0.9,
    0.5);
  SetLength(dst, Length(src));
  oldMode := GetRoundMode;
  oldSSEMode := GetSSERoundMode;
  try
    modeIdx := Ord(Low(TRoundingMode));
    while modeIdx <= Ord(High(TRoundingMode)) do begin
      SetRoundMode(TRoundingMode(modeIdx));
      SetSSERoundMode(TSSERoundingMode(modeIdx));
      count := 1;
      while count <= Length(src) do begin

        cscvtF32ToUI16(PByte(src), PByte(dst), count);

        I := 0;
        while I < count do begin
          CheckEquals(F32ToUI16Expected(src[I]), dst[I]);
          Inc(I);
        end;
        Inc(count);
      end;
      Inc(modeIdx);
    end;
  finally
    SetRoundMode(oldMode);
    SetSSERoundMode(oldSSEMode);
  end;
end;

procedure TCSCvtTests.TestF32ToUI16_SinglePrecision;
var src: TArray<Single>;
    dst: TArray<Word>;
    oldMode: TRoundingMode;
    oldSSEMode: TSSERoundingMode;
    I: Integer;
{$if defined(ASMx86) or defined(CPUX64)}
const expected = 19660;
{$else}
const expected = 19661;
{$endif}
begin
  src := TArray<Single>.Create(0.3, 0.3, 0.3, 0.3, 0.3, 0.3, 0.3, 0.3, 0.3);
  SetLength(dst, Length(src));
  oldMode := SetRoundMode(rmNearest);
  oldSSEMode := SetSSERoundMode(rmNearest);
  try
    cscvtF32ToUI16(PByte(src), PByte(dst), Length(src));

    I := 0;
    while I < Length(dst) do begin
      CheckEquals(expected, dst[I]);
      Inc(I);
    end;
  finally
    SetRoundMode(oldMode);
    SetSSERoundMode(oldSSEMode);
  end;
end;
{$WARN SYMBOL_PLATFORM ON}

procedure TCSCvtTests.TestF64ToUI8_3;
var src: TArray<Double>;
    dst: TArray<Byte>;
    I: Integer;
begin
  src := TArray<Double>.Create(-1, 0.5, 2);
  SetLength(dst, Length(src));

  cscvtF64ToUI8(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(255, 255*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF64ToUI8_8;
var src: TArray<Double>;
    dst: TArray<Byte>;
    I: Integer;
begin
  src := TArray<Double>.Create(-1, 0, 0.5, 1, 2, 1, 0.5, 0);
  SetLength(dst, Length(src));

  cscvtF64ToUI8(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(255, 255*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF64ToUI8_10;
var src: TArray<Double>;
    dst: TArray<Byte>;
    I: Integer;
begin
  src := TArray<Double>.Create(-1, 0, 0.5, 1, 2, 1, 0.5, 0, 0.5, 4);
  SetLength(dst, Length(src));

  cscvtF64ToUI8(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(255, 255*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF64ToUI8_Counts;
var src: TArray<Double>;
    dst: TArray<Byte>;
    count, I: Integer;
begin
  src := TArray<Double>.Create(-1, 0, 0.1, 0.25, 0.5, 0.75, 0.9, 1, 2);

  cscvtF64ToUI8(nil, nil, 0);

  count := 0;
  while count <= Length(src) do begin
    SetLength(dst, count + 2);
    FillChar(dst[0], Length(dst), $A5);

    cscvtF64ToUI8(PByte(src), @dst[1], count);

    CheckEquals($A5, dst[0]);
    CheckEquals($A5, dst[count + 1]);
    I := 0;
    while I < count do begin
      CheckEquals(Round(Max(0, Min(255, 255*src[I]))), dst[I + 1]);
      Inc(I);
    end;
    Inc(count);
  end;
end;

procedure TCSCvtTests.TestF64ToUI8_Saturation;
var src: TArray<Double>;
    dst: TArray<Byte>;
begin
  src := TArray<Double>.Create(NegInfinity, -1e300, -1, 0, 1e-300, 1, 2, 1e300,
    Infinity, NegInfinity, Infinity, 1e300, -1e300, Infinity, NegInfinity);
  SetLength(dst, Length(src));

  cscvtF64ToUI8(PByte(src), PByte(dst), Length(src));

  CheckEquals([0, 0, 0, 0, 0, 255, 255, 255, 255, 0, 255, 255, 0, 255, 0], dst);
end;

procedure TCSCvtTests.TestF64ToUI8_Rounding;
var src: TArray<Double>;
    dst: TArray<Byte>;
begin
  src := TArray<Double>.Create(0.5 - 1e-12, 0.5, 0.5 + 1e-12, 0.25,
    0.5 - 1e-12, 0.5, 0.5 + 1e-12);
  SetLength(dst, Length(src));

  cscvtF64ToUI8(PByte(src), PByte(dst), Length(src));

  CheckEquals([127, 128, 128, 64, 127, 128, 128], dst);
end;

procedure TCSCvtTests.TestF64ToUI16_3;
var src: TArray<Double>;
    dst: TArray<Word>;
    I: Integer;
begin
  src := TArray<Double>.Create(-1, 0.5, 2);
  SetLength(dst, Length(src));

  cscvtF64ToUI16(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(65535, 65535*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF64ToUI16_8;
var src: TArray<Double>;
    dst: TArray<Word>;
    I: Integer;
begin
  src := TArray<Double>.Create(-1, 0, 0.5, 1, 2, 1, 0.5, 0);
  SetLength(dst, Length(src));

  cscvtF64ToUI16(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(65535, 65535*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF64ToUI16_10;
var src: TArray<Double>;
    dst: TArray<Word>;
    I: Integer;
begin
  src := TArray<Double>.Create(-1, 0, 0.5, 1, 2, 1, 0.5, 0, 0.5, 4);
  SetLength(dst, Length(src));

  cscvtF64ToUI16(PByte(src), PByte(dst), Length(src));

  for I := 0 to High(dst) do
    CheckEquals(Round(Max(0, Min(65535, 65535*src[I]))), dst[I]);
end;

procedure TCSCvtTests.TestF64ToUI16_Counts;
var src: TArray<Double>;
    dst: TArray<Word>;
    count, I: Integer;
begin
  src := TArray<Double>.Create(-1, 0, 0.1, 0.25, 0.5, 0.75, 0.9, 1, 2);

  cscvtF64ToUI16(nil, nil, 0);

  count := 0;
  while count <= Length(src) do begin
    SetLength(dst, count + 2);
    FillChar(dst[0], SizeOf(Word) * Length(dst), $A5);

    cscvtF64ToUI16(PByte(src), PByte(@dst[1]), count);

    CheckEquals($A5A5, dst[0]);
    CheckEquals($A5A5, dst[count + 1]);
    I := 0;
    while I < count do begin
      CheckEquals(Round(Max(0, Min(65535, 65535*src[I]))), dst[I + 1]);
      Inc(I);
    end;
    Inc(count);
  end;
end;

procedure TCSCvtTests.TestF64ToUI16_Saturation;
var src: TArray<Double>;
    dst: TArray<Word>;
    I: Integer;
const expected: array [0..14] of Word = (0, 0, 0, 0, 0, 65535, 65535, 65535,
  65535, 0, 65535, 65535, 0, 65535, 0);
begin
  src := TArray<Double>.Create(NegInfinity, -1e300, -1, 0, 1e-300, 1, 2, 1e300,
    Infinity, NegInfinity, Infinity, 1e300, -1e300, Infinity, NegInfinity);
  SetLength(dst, Length(src));

  cscvtF64ToUI16(PByte(src), PByte(dst), Length(src));

  I := 0;
  while I < Length(dst) do begin
    CheckEquals(expected[I], dst[I]);
    Inc(I);
  end;
end;

procedure TCSCvtTests.TestF64ToUI16_Rounding;
var src: TArray<Double>;
    dst: TArray<Word>;
    I: Integer;
const expected: array [0..6] of Word = (32767, 32768, 32768, 16384, 32767, 32768, 32768);
begin
  src := TArray<Double>.Create(0.5 - 1e-12, 0.5, 0.5 + 1e-12, 0.25,
    0.5 - 1e-12, 0.5, 0.5 + 1e-12);
  SetLength(dst, Length(src));

  cscvtF64ToUI16(PByte(src), PByte(dst), Length(src));

  I := 0;
  while I < Length(dst) do begin
    CheckEquals(expected[I], dst[I]);
    Inc(I);
  end;
end;

procedure TCSCvtTests.TestInterleaveUI8C3_8;
var ch0, ch1, ch2, res: TArray<Byte>;
    I: Integer;
begin
  ch0 := TArray<Byte>.Create( 1,  2,  3,  4,  5,  6,  7,  8);
  ch1 := TArray<Byte>.Create(11, 12, 13, 14, 15, 16, 17, 18);
  ch2 := TArray<Byte>.Create(21, 22, 23, 24, 25, 26, 27, 28);
  SetLength(res, 3*Length(ch0));

  _interleaveUI8C3(PByte(ch0), PByte(ch1), PByte(ch2), PByte(res), Length(ch0));

  for I := 0 to High(ch0) do begin
    CheckEquals(ch0[I], res[3*I]);
    CheckEquals(ch1[I], res[3*I + 1]);
    CheckEquals(ch2[I], res[3*I + 2]);
  end;
end;

procedure TCSCvtTests.TestInterleaveUI8C3_10;
var ch0, ch1, ch2, res: TArray<Byte>;
    I: Integer;
begin
  ch0 := TArray<Byte>.Create( 1,  2,  3,  4,  5,  6,  7,  8,  9, 10);
  ch1 := TArray<Byte>.Create(11, 12, 13, 14, 15, 16, 17, 18, 19, 20);
  ch2 := TArray<Byte>.Create(21, 22, 23, 24, 25, 26, 27, 28, 29, 30);
  SetLength(res, 3*Length(ch0));

  _interleaveUI8C3(PByte(ch0), PByte(ch1), PByte(ch2), PByte(res), Length(ch0));

  for I := 0 to High(ch0) do begin
    CheckEquals(ch0[I], res[3*I]);
    CheckEquals(ch1[I], res[3*I + 1]);
    CheckEquals(ch2[I], res[3*I + 2]);
  end;
end;

procedure TCSCvtTests.TestRGB24ToHue;
var src: TArray<TRGB24>;
    h: TArray<Single>;
    I: Integer;
const tol = 1e-4;
begin
  src := TArray<TRGB24>.Create(
    RGB24(255,   0,   0),
    RGB24(255, 255,   0),
    RGB24(  0, 255,   0),
    RGB24(  0, 255, 255),
    RGB24(  0,   0, 255),
    RGB24(255,   0, 255)
  );
  SetLength(h, Length(src));

  cscvtRGB24ToHue(PByte(src), PByte(h), Length(src));

  for I := 0 to High(h) do
    CheckEquals(60*I, h[I], tol);
end;

procedure TCSCvtTests.TestRGB24ToHSV_RndSample;
var src: TArray<TRGB24>;
    vh, vs, vv: TArray<Single>;
    h, s, v: Single;
    I: Integer;
const N = 10000;
begin
  SetLength(src, N);
  SetLength(vh, N);
  SetLength(vs, N);
  SetLength(vv, N);
  RandSeed := 1234;
  for I := 0 to High(src) do with src[I] do begin
    R := Random(255);
    G := Random(255);
    B := Random(255);
  end;

  cssepRGB24ToHSV(PByte(src), PByte(vh), PByte(vs), PByte(vv), N);

  for I := 0 to High(src) do begin
    with src[I] do
      HSV(R, G, B, h, s, v);

    CheckEquals(h, vh[I], cHSVTol, Format('Wrong Hue at position %d', [I]));
    CheckEquals(s, vs[I], cHSVTol, Format('Wrong Sat at position %d', [I]));
    CheckEquals(v, vv[I], cHSVTol, Format('Wrong Val at position %d', [I]));
  end;
end;

{$if defined(ASMx64)}


procedure TCSCvtTests.RGB24Sep16;
var vch: array [0..2] of TVec16UI8;
    src: TArray<TRGB24>;
    I: Integer;
begin
  src := TArray<TRGB24>.Create(
    RGB24(1, 2, 3), RGB24(4, 5, 6), RGB24(7, 8, 9), RGB24(9, 8, 7),
    RGB24(6, 5, 4), RGB24(3, 2, 1), RGB24(1, 3, 2), RGB24(4, 6, 5),
    RGB24(7, 9, 8), RGB24(8, 9, 7), RGB24(5, 6, 4), RGB24(2, 3, 1),
    RGB24(2, 1, 3), RGB24(5, 4, 6), RGB24(8, 7, 9), RGB24(9, 7, 8)
  );

  _RGB24Sep16(PByte(src), @vch);

  for I := 0 to High(src) do with src[I] do begin
    CheckEquals(src[I].B, vch[0, I]);
    CheckEquals(src[I].G, vch[1, I]);
    CheckEquals(src[I].R, vch[2, I]);
  end;
end;

procedure TCSCvtTests.GetMaxRngUI8;
var v: array [0..5] of TVec16UI8;
    mi, ma: Integer;
    src: TArray<TRGB24>;
    I: Integer;
begin
  src := TArray<TRGB24>.Create(
    RGB24(1, 2, 3), RGB24(4, 5, 6), RGB24(7, 8, 9), RGB24(9, 8, 7),
    RGB24(6, 5, 4), RGB24(3, 2, 1), RGB24(1, 3, 2), RGB24(4, 6, 5),
    RGB24(7, 9, 8), RGB24(8, 9, 7), RGB24(5, 6, 4), RGB24(2, 3, 1),
    RGB24(2, 1, 3), RGB24(5, 4, 6), RGB24(8, 7, 9), RGB24(9, 7, 8)
  );

  _RGB24Sep16(PByte(src), @v[0]);
  _GetMaxAndRngFromRGBCh(@v[0], @v[3]);

  for I := 0 to High(src) do with src[I] do begin
    mi := Min(R, Min(G, B));
    ma := Max(R, Max(G, B));
    CheckEquals(ma, v[3, I]);
    CheckEquals(ma - mi, v[4, I]);
  end;
end;

procedure TCSCvtTests.TestHueV16_Red;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(255, 0, 0, 16));
  SetLength(dst, 16);

  h := Hue(255, 0, 0);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16_Yellow;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(255, 255, 0, 16));
  SetLength(dst, 16);

  h := Hue(255, 255, 0);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16_Green;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(0, 255, 0, 16));
  SetLength(dst, 16);

  h := Hue(0, 255, 0);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16_Cyan;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(0, 255, 255, 16));
  SetLength(dst, 16);

  h := Hue(0, 255, 255);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16_Blue;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(0, 0, 255, 16));
  SetLength(dst, 16);

  h := Hue(0, 0, 255);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16_Magenta;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(255, 0, 255, 16));
  SetLength(dst, 16);

  h := Hue(255, 0, 255);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16_White;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(255, 255, 255, 16));
  SetLength(dst, 16);

  h := Hue(255, 255, 255);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16_Black;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(0, 0, 0, 16));
  SetLength(dst, 16);

  h := Hue(0, 0, 0);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16_R200G100B0;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(200, 100, 0, 16));
  SetLength(dst, 16);

  h := Hue(200, 100, 0);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16_R0G200B100;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(0, 200, 100, 16));
  SetLength(dst, 16);

  h := Hue(0, 200, 100);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16_R100G0B200;
var src: TArray<Byte>;
    dst: TArray<Single>;
    h: Single;
    I: Integer;
begin
  src := AppendMaRng(RGBChannelArray(100, 0, 200, 16));
  SetLength(dst, 16);

  h := Hue(100, 0, 200);

  _Hue16(PByte(src), PByte(dst));
  for I := 0 to High(dst) do
    CheckEquals(h, dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestHueV16;
var clrs: TArray<TRGB24>;
    src: TArray<Byte>;
    dst, h: TArray<Single>;
    I: Integer;
begin
  clrs := TArray<TRGB24>.Create(
    RGB24(255,   0,   0),
    RGB24(255, 255,   0),
    RGB24(  0, 255,   0),
    RGB24(  0, 255, 255),
    RGB24(  0,   0, 255),
    RGB24(255,   0, 255),
    RGB24(255,   0,   0),
    RGB24(255, 255,   0),

    RGB24(100, 200,   0),
    RGB24(100, 200, 120),
    RGB24(120, 100, 200),
    RGB24(  0, 100, 200),
    RGB24(  0, 200, 100),
    RGB24(100,   0, 200),
    RGB24(200,   0, 100),
    RGB24(100, 100, 100)
  );
  src := AppendMaRng(SeparateRGBChannels(clrs));
  SetLength(dst, Length(clrs));

  _Hue16(PByte(src), PByte(dst));

  SetLength(h, Length(dst));
  for I := 0 to High(h) do with clrs[I] do
    h[I] := Hue(R, G, B);

  for I := 0 to High(dst) do
    CheckEquals(h[I], dst[I], cHSVTol);
end;

procedure TCSCvtTests.TestSV16;
var src: TArray<Byte>;
    s, v: TArray<Single>;
    I: Integer;
begin
  src := TArray<Byte>.Create(
    1,   2,  3,  4,  5,  6,  7,  8,  9,  1, 11, 12, 13, 14, 15, 16, // max(r,g,b)
    32, 31, 30, 29, 28, 27, 26, 25, 24, 23, 22, 21, 20, 19, 18, 17  // max(r,g,b) - min(r,g,b)
  );
  SetLength(s, 16);
  SetLength(v, 16);

  _SV16(PByte(src), PByte(s), PByte(v));

  for I := 0 to 15 do begin
    CheckEquals(src[I]/255, v[I], cHSVTol);
    CheckEquals(src[16 + I] / src[I], s[I], cHSVTol);
  end;
end;

procedure TCSCvtTests.TestSV16_V0;
var src: TArray<Byte>;
    s, v: TArray<Single>;
    I: Integer;
begin
  SetLength(src, 32);
  SetLength(s, 16);
  SetLength(v, 16);

  _SV16(PByte(src), PByte(s), PByte(v));

  for I := 0 to 15 do begin
    CheckEquals(0, v[I], cHSVTol);
    CheckEquals(0, s[I], cHSVTol);
  end;
end;

procedure TCSCvtTests.TestSV16_R239G223B46;
var src: TArray<Byte>;
    s, v: TArray<Single>;
    I: Integer;
begin
  src := TArray<Byte>.Create(
    239, 197, 242, 215, 163, 228, 182, 179, 243, 161, 154, 211, 254, 190, 152, 251,
    193, 159, 234, 209,  94, 172, 161, 164, 195, 102, 131, 101, 240,  97, 103, 184
  );
  SetLength(s, 16);
  SetLength(v, 16);

  _SV16(PByte(src), PByte(s), PByte(v));

  for I := 0 to 15 do begin
    CheckEquals(src[I]/255, v[I], cHSVTol);
    CheckEquals(src[16 + I] / src[I], s[I], cHSVTol);
  end;
end;

{$endif}

procedure HSVToRGB(const h, s, v: Single; out r, g, b: Single); inline;
begin
  cscvtHSVToRGB(
    System.PSingle(@h), System.PSingle(@s), System.PSingle(@v),
    System.PSingle(@r), System.PSingle(@g), System.PSingle(@b),
    1
  );
end;

procedure TCSCvtTests.CvtHSV2RGB_Red;
var h, s, v, r, g, b: Single;
begin
  h := 0; s := 1; v := 1;
  r := 0; g := 0; b := 0;
  HSVToRGB(h, s, v, r, g, b);
  CheckEquals(1, r, sTol);
  CheckEquals(0, g, sTol);
  CheckEquals(0, b, sTol);
end;

procedure TCSCvtTests.CvtHSV2RGB_Yellow;
var h, s, v, r, g, b: Single;
begin
  h := 60; s := 1; v := 1;
  r := 0; g := 0; b := 0;
  HSVToRGB(h, s, v, r, g, b);
  CheckEquals(1, r, sTol);
  CheckEquals(1, g, sTol);
  CheckEquals(0, b, sTol);
end;

procedure TCSCvtTests.CvtHSV2RGB_Green;
var h, s, v, r, g, b: Single;
begin
  h := 120; s := 1; v := 1;
  r := 0; g := 0; b := 0;
  HSVToRGB(h, s, v, r, g, b);
  CheckEquals(0, r, sTol);
  CheckEquals(1, g, sTol);
  CheckEquals(0, b, sTol);
end;

procedure TCSCvtTests.CvtHSV2RGB_Cyan;
var h, s, v, r, g, b: Single;
begin
  h := 180; s := 1; v := 1;
  r := 0; g := 0; b := 0;
  HSVToRGB(h, s, v, r, g, b);
  CheckEquals(0, r, sTol);
  CheckEquals(1, g, sTol);
  CheckEquals(1, b, sTol);
end;

procedure TCSCvtTests.CvtHSV2RGB_Blue;
var h, s, v, r, g, b: Single;
begin
  h := 240; s := 1; v := 1;
  r := 0; g := 0; b := 0;
  HSVToRGB(h, s, v, r, g, b);
  CheckEquals(0, r, sTol);
  CheckEquals(0, g, sTol);
  CheckEquals(1, b, sTol);
end;

procedure TCSCvtTests.CvtHSV2RGB_Magenta;
var h, s, v, r, g, b: Single;
begin
  h := 300; s := 1; v := 1;
  r := 0; g := 0; b := 0;
  HSVToRGB(h, s, v, r, g, b);
  CheckEquals(1, r, sTol);
  CheckEquals(0, g, sTol);
  CheckEquals(1, b, sTol);
end;

procedure TCSCvtTests.CvtHSV2RGB_H360;
var h, s, v, r, g, b: Single;
begin
  h := 360; s := 1; v := 1;
  r := 0; g := 0; b := 0;
  HSVToRGB(h, s, v, r, g, b);
  CheckEquals(1, r, sTol);
  CheckEquals(0, g, sTol);
  CheckEquals(0, b, sTol);
end;

procedure TCSCvtTests.CvtHSV2RGB_YellowPlus360;
var h, s, v, r, g, b: Single;
begin
  h := 60 + 360; s := 1; v := 1;
  r := 0; g := 0; b := 0;
  HSVToRGB(h, s, v, r, g, b);
  CheckEquals(1, r, sTol);
  CheckEquals(1, g, sTol);
  CheckEquals(0, b, sTol);
end;

procedure TCSCvtTests.CvtHSV2RGB24;
var h, s, v: TArray<Single>;
    rgb: TArray<TRGB24>;
begin
  h := TArray<Single>.Create(0, 60, 120, 180, 240, 300);
  s := TArray<Single>.Create(1, 1, 1, 1, 1, 1);
  v := TArray<Single>.Create(1, 1, 1, 1, 1, 1);
  SetLength(rgb, Length(h));

  _combineHSVToRGB24(PByte(h), PByte(s), PByte(v), PByte(rgb), Length(h));

  CheckEquals(255, rgb[0].R);
  CheckEquals(0,   rgb[0].G);
  CheckEquals(0,   rgb[0].B);

  CheckEquals(255, rgb[1].R);
  CheckEquals(255, rgb[1].G);
  CheckEquals(0,   rgb[1].B);

  CheckEquals(0,   rgb[2].R);
  CheckEquals(255, rgb[2].G);
  CheckEquals(0,   rgb[2].B);

  CheckEquals(0,   rgb[3].R);
  CheckEquals(255, rgb[3].G);
  CheckEquals(255, rgb[3].B);

  CheckEquals(0,   rgb[4].R);
  CheckEquals(0,   rgb[4].G);
  CheckEquals(255, rgb[4].B);

  CheckEquals(255, rgb[5].R);
  CheckEquals(0,   rgb[5].G);
  CheckEquals(255, rgb[5].B);
end;

procedure TCSCvtTests.SepRGB24ToBGR_3;
var r, g, b: TArray<Byte>;
    rgb: TArray<TRGB24>;
begin
  rgb := TArray<TRGB24>.Create(RGB24(0, 10, 20), RGB24(1, 11, 21), RGB24(2, 12, 22));
  SetLength(r, Length(rgb));
  SetLength(g, Length(rgb));
  SetLength(b, Length(rgb));

  _separateUI8C3(PByte(rgb), PByte(b), PByte(g), PByte(r), Length(rgb));

  CheckEquals([ 0,  1,  2], r);
  CheckEquals([10, 11, 12], g);
  CheckEquals([20, 21, 22], b);
end;

procedure TCSCvtTests.SepRGB24ToBGR_4;
var r, g, b: TArray<Byte>;
    rgb: TArray<TRGB24>;
begin
  rgb := TArray<TRGB24>.Create(RGB24(0, 10, 20), RGB24(1, 11, 21), RGB24(2, 12, 22), RGB24(3, 13, 23));
  SetLength(r, Length(rgb));
  SetLength(g, Length(rgb));
  SetLength(b, Length(rgb));

  _separateUI8C3(PByte(rgb), PByte(b), PByte(g), PByte(r), Length(rgb));

  CheckEquals([ 0,  1,  2,  3], r);
  CheckEquals([10, 11, 12, 13], g);
  CheckEquals([20, 21, 22, 23], b);
end;

procedure TCSCvtTests.SepRGB24ToBGR_5;
var r, g, b: TArray<Byte>;
    rgb: TArray<TRGB24>;
begin
  rgb := TArray<TRGB24>.Create(
    RGB24(0, 10, 20), RGB24(1, 11, 21), RGB24(2, 12, 22),
    RGB24(3, 13, 23), RGB24(4, 14, 24)
  );
  SetLength(r, Length(rgb));
  SetLength(g, Length(rgb));
  SetLength(b, Length(rgb));

  _separateUI8C3(PByte(rgb), PByte(b), PByte(g), PByte(r), Length(rgb));

  CheckEquals([ 0,  1,  2,  3,  4], r);
  CheckEquals([10, 11, 12, 13, 14], g);
  CheckEquals([20, 21, 22, 23, 24], b);
end;

procedure TCSCvtTests.SepRGB24ToBGR_F32_3;
var r, g, b: TArray<Single>;
    rgb: TArray<TRGB24>;
begin
  rgb := TArray<TRGB24>.Create(RGB24(0, 10, 20), RGB24(1, 11, 21), RGB24(2, 12, 22));
  SetLength(r, Length(rgb));
  SetLength(g, Length(rgb));
  SetLength(b, Length(rgb));

  _separateUI8ToF32C3(PByte(rgb), PByte(b), PByte(g), PByte(r), Length(rgb));

  CheckEquals([ 0/255,  1/255,  2/255], r, sTol);
  CheckEquals([10/255, 11/255, 12/255], g, sTol);
  CheckEquals([20/255, 21/255, 22/255], b, sTol);
end;

procedure TCSCvtTests.SepRGB24ToBGR_F32_4;
var r, g, b: TArray<Single>;
    rgb: TArray<TRGB24>;
begin
  rgb := TArray<TRGB24>.Create(RGB24(0, 10, 20), RGB24(1, 11, 21), RGB24(2, 12, 22), RGB24(3, 13, 23));
  SetLength(r, Length(rgb));
  SetLength(g, Length(rgb));
  SetLength(b, Length(rgb));

  _separateUI8ToF32C3(PByte(rgb), PByte(b), PByte(g), PByte(r), Length(rgb));

  CheckEquals([ 0/255,  1/255,  2/255,  3/255], r, sTol);
  CheckEquals([10/255, 11/255, 12/255, 13/255], g, sTol);
  CheckEquals([20/255, 21/255, 22/255, 23/255], b, sTol);
end;

procedure TCSCvtTests.SepRGB24ToBGR_F32_5;
var r, g, b: TArray<Single>;
    rgb: TArray<TRGB24>;
begin
  rgb := TArray<TRGB24>.Create(
    RGB24(0, 10, 20), RGB24(1, 11, 21), RGB24(2, 12, 22),
    RGB24(3, 13, 23), RGB24(4, 14, 24)
  );
  SetLength(r, Length(rgb));
  SetLength(g, Length(rgb));
  SetLength(b, Length(rgb));

  _separateUI8ToF32C3(PByte(rgb), PByte(b), PByte(g), PByte(r), Length(rgb));

  CheckEquals([ 0/255,  1/255,  2/255,  3/255,  4/255], r, sTol);
  CheckEquals([10/255, 11/255, 12/255, 13/255, 14/255], g, sTol);
  CheckEquals([20/255, 21/255, 22/255, 23/255, 24/255], b, sTol);
end;

procedure TCSCvtTests.InterleaveBGRToRGB24_F32_3;
var r, g, b: TArray<Single>;
    rgb: TArray<TRGB24>;
begin
  r := TArray<Single>.Create (0/255,  1/255,  2/255);
  g := TArray<Single>.Create(10/255, 11/255, 12/255);
  b := TArray<Single>.Create(20/255, 21/255, 22/255);
  SetLength(rgb, Length(r));

  _interleaveF32ToUI8C3(PByte(b), PByte(g), PByte(r), PByte(rgb), Length(rgb));

  CheckEquals( 0, rgb[0].R);
  CheckEquals(10, rgb[0].G);
  CheckEquals(20, rgb[0].B);

  CheckEquals( 1, rgb[1].R);
  CheckEquals(11, rgb[1].G);
  CheckEquals(21, rgb[1].B);

  CheckEquals( 2, rgb[2].R);
  CheckEquals(12, rgb[2].G);
  CheckEquals(22, rgb[2].B);
end;

procedure TCSCvtTests.InterleaveBGRToRGB24_F32_4;
var r, g, b: TArray<Single>;
    rgb: TArray<TRGB24>;
begin
  r := TArray<Single>.Create (0/255,  1/255,  2/255,  3/255);
  g := TArray<Single>.Create(10/255, 11/255, 12/255, 13/255);
  b := TArray<Single>.Create(20/255, 21/255, 22/255, 23/255);
  SetLength(rgb, Length(r));

  _interleaveF32ToUI8C3(PByte(b), PByte(g), PByte(r), PByte(rgb), Length(rgb));

  CheckEquals( 0, rgb[0].R);
  CheckEquals(10, rgb[0].G);
  CheckEquals(20, rgb[0].B);

  CheckEquals( 1, rgb[1].R);
  CheckEquals(11, rgb[1].G);
  CheckEquals(21, rgb[1].B);

  CheckEquals( 2, rgb[2].R);
  CheckEquals(12, rgb[2].G);
  CheckEquals(22, rgb[2].B);

  CheckEquals( 3, rgb[3].R);
  CheckEquals(13, rgb[3].G);
  CheckEquals(23, rgb[3].B);
end;

procedure TCSCvtTests.InterleaveBGRToRGB24_F32_5;
var r, g, b: TArray<Single>;
    rgb: TArray<TRGB24>;
begin
  r := TArray<Single>.Create (0/255,  1/255,  2/255,  3/255,  4/255);
  g := TArray<Single>.Create(10/255, 11/255, 12/255, 13/255, 14/255);
  b := TArray<Single>.Create(20/255, 21/255, 22/255, 23/255, 24/255);
  SetLength(rgb, Length(r));

  _interleaveF32ToUI8C3(PByte(b), PByte(g), PByte(r), PByte(rgb), Length(rgb));

  CheckEquals( 0, rgb[0].R);
  CheckEquals(10, rgb[0].G);
  CheckEquals(20, rgb[0].B);

  CheckEquals( 1, rgb[1].R);
  CheckEquals(11, rgb[1].G);
  CheckEquals(21, rgb[1].B);

  CheckEquals( 2, rgb[2].R);
  CheckEquals(12, rgb[2].G);
  CheckEquals(22, rgb[2].B);

  CheckEquals( 3, rgb[3].R);
  CheckEquals(13, rgb[3].G);
  CheckEquals(23, rgb[3].B);

  CheckEquals( 4, rgb[4].R);
  CheckEquals(14, rgb[4].G);
  CheckEquals(24, rgb[4].B);
end;

{$endregion}

initialization

  RegisterTest(TIntensityConversionTests.Suite);
  RegisterTest(TCSCvtTests.Suite);

end.
