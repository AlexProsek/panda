unit panda.ImgProc.Tests.Padding;

interface

uses
    TestFramework
  , panda.ImgProc.Types
  , panda.ImgProc.Padding
  ;

type
  TImagePaddingTests = class(TTestCase)
  protected
    procedure CheckPixels(const aImage: IImage<Byte>; const aExpected: array of Byte);
    procedure CheckImages(const aExpected, aActual: IImage<Byte>);
    procedure CheckWidePadding(aType: TImgPaddingType; const aExpected: array of Byte);
    procedure CheckSourceStride(aStride: NativeInt);
    procedure CheckDestinationStride(aStride: NativeInt);
  published
    procedure AsymmetricEdges;
    procedure ZeroBorders;
    procedure SingletonEdges;
    procedure NegativeSourceStride;
    procedure PaddedSourceStride;
    procedure NegativeDestinationStride;
    procedure PaddedDestinationStride;
    procedure SplitIntoPaddedPlanes;
    procedure ConstantByte;
    procedure ConstantSingle;
    procedure ConstantDefault;
    procedure ConstantRGB;
    procedure ReversedRGB;
    procedure PeriodicBorders;
    procedure ReflectedBorders;
    procedure ReversedBorders;
    procedure PeriodicCorners;
    procedure ReflectedCorners;
    procedure ReversedCorners;
    procedure TwoPixelReflections;
  end;

implementation

uses
    System.Math
  , panda.ImgProc.Images
  , panda.ImgProc.CSCvt
  ;

procedure TImagePaddingTests.AsymmetricEdges;
var source, padded: IImage<Single>;
    padding: TImgPadding;
    y, x: Integer;
begin
  source := TImgUt.AsImage<Single>([[Single(1),2,3], [Single(4),5,6]]);
  padding.Init(3, 1, 2, 4);

  padded := padding.Pad<Single>(source);

  CheckEquals(9, padded.Width);
  CheckEquals(6, padded.Height);
  y := 0;
  while y < padded.Height do begin
    x := 0;
    while x < padded.Width do begin
      CheckEquals(1 + EnsureRange(y - 3, 0, 1) * 3 + EnsureRange(x - 2, 0, 2),
        PSingle(padded.Data + y * padded.WidthStep + x * SizeOf(Single))^, 0);
      Inc(x);
    end;
    Inc(y);
  end;
end;

procedure TImagePaddingTests.ZeroBorders;
var source, padded: IImage<Byte>;
    padding: TImgPadding;
    method: Integer;
begin
  source := TImgUt.ConstantImage<Byte>(2, 3, 17);

  method := Ord(Low(TImgPaddingType));
  while method <= Ord(High(TImgPaddingType)) do begin
    padding.Init(0, 0, 0, 0, TImgPaddingType(method));

    padded := padding.Pad<Byte>(source, 9);
    padding.Fill<Byte>(source, 9);

    CheckTrue(source.Data <> padded.Data);
    CheckPixels(source, [17,17,17,17,17,17]);
    CheckImages(source, padded);
    CheckEquals(2, padded.Width);
    CheckEquals(3, padded.Height);

    padded.Data^ := 99;

    CheckEquals(17, source.Data^);
    Inc(method);
  end;
end;

procedure TImagePaddingTests.SingletonEdges;
var source, padded: IImage<Single>;
    padding: TImgPadding;
    method, y: Integer;
    pixel, rowEnd: PSingle;
begin
  source := TImgUt.ConstantImage<Single>(1, 1, 0.25);

  method := Ord(Low(TImgPaddingType));
  while method <= Ord(High(TImgPaddingType)) do begin
    if TImgPaddingType(method) <> ptConstant then begin
      padding.Init(7, 2, 4, 8, TImgPaddingType(method));

      padded := padding.Pad<Single>(source);

      for y := 0 to padded.Height - 1 do begin
        pixel := Pointer(padded.Data + y * padded.WidthStep);
        rowEnd := pixel;
        Inc(rowEnd, padded.Width);
        while pixel <> rowEnd do begin
          CheckEquals(0.25, pixel^, 0);
          Inc(pixel);
        end;
      end;
    end;
    Inc(method);
  end;
end;

procedure TImagePaddingTests.NegativeSourceStride;
begin
  CheckSourceStride(-4);
end;

procedure TImagePaddingTests.PaddedSourceStride;
begin
  CheckSourceStride(4);
end;

procedure TImagePaddingTests.NegativeDestinationStride;
begin
  CheckDestinationStride(-12);
end;

procedure TImagePaddingTests.PaddedDestinationStride;
begin
  CheckDestinationStride(12);
end;

procedure TImagePaddingTests.SplitIntoPaddedPlanes;
var input: IImage<TRGB24>;
    padded, interiors: array [0..2] of IImage<Single>;
    padding: TImgPadding;
    w, channel, x: Integer;
begin
  padding.Init(0, 0, 5, 5);
  w := 1;
  while w <= 256 do begin
    input := TNDAImg<TRGB24>.Create(w, 1);
    x := 0;
    while x < w do begin
      PRGB24(input.Data + x * 3)^ := RGB24(x, 255 - x, (x * 17) mod 256);
      Inc(x);
    end;
    channel := 0;
    while channel < 3 do begin
      padded[channel] := TNDAImg<Single>.Create(w + 10, 1);
      interiors[channel] := TImgUt.AsImage<Single>(padded[channel].Data + 20,
        w, 1, padded[channel].WidthStep);
      Inc(channel);
    end;

    RGBSeparate(input, interiors[0], interiors[1], interiors[2]);
    channel := 0;
    while channel < 3 do begin
      padding.Fill<Single>(padded[channel]);
      Inc(channel);
    end;

    x := 0;
    while x < w + 10 do begin
      CheckEquals(EnsureRange(x - 5, 0, w - 1) / 255,
        PSingle(padded[0].Data + x * 4)^, 1E-6);
      CheckEquals((255 - EnsureRange(x - 5, 0, w - 1)) / 255,
        PSingle(padded[1].Data + x * 4)^, 1E-6);
      CheckEquals(((EnsureRange(x - 5, 0, w - 1) * 17) mod 256) / 255,
        PSingle(padded[2].Data + x * 4)^, 1E-6);
      Inc(x);
    end;
    if w = 17 then w := 256 else Inc(w);
  end;
end;

procedure TImagePaddingTests.CheckPixels(const aImage: IImage<Byte>;
  const aExpected: array of Byte);
var y: NativeInt;
    pixel, rowEnd, expected: PByte;
begin
  CheckEquals(Length(aExpected), aImage.Width * aImage.Height);
  expected := @aExpected[0];
  for y := 0 to aImage.Height - 1 do begin
    pixel := aImage.Data + y * aImage.WidthStep;
    rowEnd := pixel + aImage.Width;
    while pixel <> rowEnd do begin
      CheckEquals(expected^, pixel^);
      Inc(expected);
      Inc(pixel);
    end;
  end;
end;

procedure TImagePaddingTests.CheckImages(const aExpected, aActual: IImage<Byte>);
var y: NativeInt;
    expected, actual, rowEnd: PByte;
begin
  CheckEquals(aExpected.Width, aActual.Width);
  CheckEquals(aExpected.Height, aActual.Height);
  for y := 0 to aActual.Height - 1 do begin
    expected := aExpected.Data + y * aExpected.WidthStep;
    actual := aActual.Data + y * aActual.WidthStep;
    rowEnd := actual + aActual.Width;
    while actual <> rowEnd do begin
      CheckEquals(expected^, actual^);
      Inc(expected);
      Inc(actual);
    end;
  end;
end;

procedure TImagePaddingTests.CheckWidePadding(aType: TImgPaddingType;
  const aExpected: array of Byte);
var source, padded: IImage<Byte>;
    padding: TImgPadding;
begin
  source := TImgUt.AsImage<Byte>([[Byte(1),2,3]]);
  padding.Init(0, 0, 8, 7, aType);

  padded := padding.Pad<Byte>(source);

  CheckEquals(18, padded.Width);
  CheckEquals(1, padded.Height);
  CheckPixels(padded, aExpected);

  source := TImgUt.AsImage<Byte>([[Byte(1)], [Byte(2)], [Byte(3)]]);
  padding.Init(8, 7, 0, 0, aType);

  padded := padding.Pad<Byte>(source);

  CheckEquals(1, padded.Width);
  CheckEquals(18, padded.Height);
  CheckPixels(padded, aExpected);
end;

procedure TImagePaddingTests.CheckSourceStride(aStride: NativeInt);
var data: array [0..7] of Byte;
    source, normal, padded, expected: IImage<Byte>;
    padding: TImgPadding;
    method: Integer;
begin
  FillChar(data, SizeOf(data), $A5);
  if aStride < 0 then
    source := TImgUt.AsImage<Byte>(@data[4], 2, 2, aStride)
  else
    source := TImgUt.AsImage<Byte>(@data[0], 2, 2, aStride);
  source.Data[0] := 1;
  source.Data[1] := 2;
  source.Data[aStride] := 3;
  source.Data[aStride + 1] := 4;
  normal := TImgUt.AsImage<Byte>([[Byte(1),2], [Byte(3),4]]);

  method := Ord(Low(TImgPaddingType));
  while method <= Ord(High(TImgPaddingType)) do begin
    padding.Init(3, 2, 4, 1, TImgPaddingType(method));

    padded := padding.Pad<Byte>(source, 9);
    expected := padding.Pad<Byte>(normal, 9);

    CheckImages(expected, padded);
    CheckImages(normal, source);
    CheckEquals($A5, data[2]);
    CheckEquals($A5, data[3]);
    CheckEquals($A5, data[6]);
    CheckEquals($A5, data[7]);
    Inc(method);
  end;
end;

procedure TImagePaddingTests.CheckDestinationStride(aStride: NativeInt);
var data: array [0..91] of Byte;
    source, destination, expected: IImage<Byte>;
    padding: TImgPadding;
    method, y: Integer;
    row, pixel, rowEnd: PByte;
begin
  source := TImgUt.AsImage<Byte>([[Byte(1),2,3], [Byte(4),5,6]]);
  if aStride < 0 then
    destination := TImgUt.AsImage<Byte>(@data[76], 9, 7, aStride)
  else
    destination := TImgUt.AsImage<Byte>(@data[4], 9, 7, aStride);

  method := Ord(Low(TImgPaddingType));
  while method <= Ord(High(TImgPaddingType)) do begin
    padding.Init(3, 2, 4, 2, TImgPaddingType(method));
    FillChar(data, SizeOf(data), $A5);
    row := destination.Data + padding.Top * aStride + padding.Left;
    for y := 0 to source.Height - 1 do begin
      Move((source.Data + y * source.WidthStep)^, row^, source.Width);
      Inc(row, aStride);
    end;
    expected := padding.Pad<Byte>(source, 9);

    padding.Fill<Byte>(destination, 9);

    CheckImages(expected, destination);
    for y := 0 to destination.Height - 1 do begin
      pixel := destination.Data + y * aStride + destination.Width;
      rowEnd := pixel + 3;
      while pixel <> rowEnd do begin
        CheckEquals($A5, pixel^);
        Inc(pixel);
      end;
    end;
    CheckEquals($A5, data[0]);
    CheckEquals($A5, data[1]);
    CheckEquals($A5, data[2]);
    CheckEquals($A5, data[3]);
    CheckEquals($A5, data[88]);
    CheckEquals($A5, data[89]);
    CheckEquals($A5, data[90]);
    CheckEquals($A5, data[91]);
    Inc(method);
  end;
end;

procedure TImagePaddingTests.ConstantByte;
var source, padded: IImage<Byte>;
    padding: TImgPadding;
begin
  source := TImgUt.AsImage<Byte>([[Byte(1),2,3], [Byte(4),5,6]]);
  padding.Init(2, 1, 1, 2, ptConstant);

  padded := padding.Pad<Byte>(source, 9);

  CheckEquals(6, padded.Width);
  CheckEquals(5, padded.Height);
  CheckPixels(padded, [9,9,9,9,9,9,
                       9,9,9,9,9,9,
                       9,1,2,3,9,9,
                       9,4,5,6,9,9,
                       9,9,9,9,9,9]);
end;

procedure TImagePaddingTests.ConstantSingle;
var source, padded: IImage<Single>;
    padding: TImgPadding;
    y: NativeInt;
    pixel, rowEnd: PSingle;
begin
  source := TImgUt.ConstantImage<Single>(2, 2, 0.25);
  padding.Init(2, 1, 1, 2, ptConstant);

  padded := padding.Pad<Single>(source, -0.5);

  for y := 0 to padded.Height - 1 do begin
    pixel := Pointer(padded.Data + y * padded.WidthStep);
    rowEnd := pixel;
    Inc(rowEnd, padded.Width);
    while pixel <> rowEnd do begin
      if (y >= 2) and (y < 4) and
        (PByte(pixel) >= padded.Data + y * padded.WidthStep + SizeOf(Single)) and
        (PByte(pixel) < padded.Data + y * padded.WidthStep + 3 * SizeOf(Single)) then
        CheckEquals(0.25, pixel^, 0)
      else
        CheckEquals(-0.5, pixel^, 0);
      Inc(pixel);
    end;
  end;
end;

procedure TImagePaddingTests.ConstantDefault;
var source, padded: IImage<Byte>;
    padding: TImgPadding;
begin
  source := TImgUt.AsImage<Byte>([[Byte(1),2]]);
  padding.Init(1, 1, 1, 1, ptConstant);

  padded := padding.Pad<Byte>(source);

  CheckPixels(padded, [0,0,0,0,
                       0,1,2,0,
                       0,0,0,0]);

  FillChar(padded.Data^, padded.Width * padded.Height, 9);
  padded.Data[padded.WidthStep + 1] := 1;
  padded.Data[padded.WidthStep + 2] := 2;

  padding.Fill<Byte>(padded);

  CheckPixels(padded, [0,0,0,0,
                       0,1,2,0,
                       0,0,0,0]);
end;

procedure TImagePaddingTests.ConstantRGB;
var source, padded: IImage<TRGB24>;
    padding: TImgPadding;
    value, expected: TRGB24;
    y: NativeInt;
    row: PByte;
    pixel, rowEnd: PRGB24;
begin
  source := TNDAImg<TRGB24>.Create(2, 1);
  PRGB24(source.Data)^ := RGB24(10, 20, 30);
  PRGB24(source.Data + SizeOf(TRGB24))^ := RGB24(40, 50, 60);
  value := RGB24(70, 80, 90);
  padding.Init(1, 1, 2, 1, ptConstant);

  padded := padding.Pad<TRGB24>(source, value);

  CheckEquals(5, padded.Width);
  CheckEquals(3, padded.Height);
  for y := 0 to padded.Height - 1 do begin
    row := padded.Data + y * padded.WidthStep;
    pixel := Pointer(row);
    rowEnd := pixel;
    Inc(rowEnd, padded.Width);
    while pixel <> rowEnd do begin
      expected := value;
      if y = 1 then begin
        if PByte(pixel) = row + 2 * SizeOf(TRGB24) then
          expected := RGB24(10, 20, 30);
        if PByte(pixel) = row + 3 * SizeOf(TRGB24) then
          expected := RGB24(40, 50, 60);
      end;
      CheckEquals(expected.R, pixel.R);
      CheckEquals(expected.G, pixel.G);
      CheckEquals(expected.B, pixel.B);
      Inc(pixel);
    end;
  end;
end;

procedure TImagePaddingTests.ReversedRGB;
const indices: array [0..8] of Byte = (2,1,0, 0,1,2, 2,1,0);
var source, padded: IImage<TRGB24>;
    padding: TImgPadding;
    pixel, rowEnd, expected: PRGB24;
    index: PByte;
begin
  source := TNDAImg<TRGB24>.Create(3, 1);
  PRGB24(source.Data)^ := RGB24(10, 20, 30);
  PRGB24(source.Data + SizeOf(TRGB24))^ := RGB24(40, 50, 60);
  PRGB24(source.Data + 2 * SizeOf(TRGB24))^ := RGB24(70, 80, 90);
  padding.Init(0, 0, 3, 3, ptReversed);

  padded := padding.Pad<TRGB24>(source);

  CheckEquals(9, padded.Width);
  CheckEquals(1, padded.Height);
  pixel := Pointer(padded.Data);
  rowEnd := pixel;
  Inc(rowEnd, padded.Width);
  index := @indices[0];
  while pixel <> rowEnd do begin
    expected := Pointer(source.Data + index^ * SizeOf(TRGB24));
    CheckEquals(expected.R, pixel.R);
    CheckEquals(expected.G, pixel.G);
    CheckEquals(expected.B, pixel.B);
    Inc(index);
    Inc(pixel);
  end;
end;

procedure TImagePaddingTests.PeriodicBorders;
begin
  CheckWidePadding(ptPeriodic, [2,3,1,2,3,1,2,3, 1,2,3, 1,2,3,1,2,3,1]);
end;

procedure TImagePaddingTests.ReflectedBorders;
begin
  CheckWidePadding(ptReflected, [1,2,3,2,1,2,3,2, 1,2,3, 2,1,2,3,2,1,2]);
end;

procedure TImagePaddingTests.ReversedBorders;
begin
  CheckWidePadding(ptReversed, [2,1,1,2,3,3,2,1, 1,2,3, 3,2,1,1,2,3,3]);
end;

procedure TImagePaddingTests.PeriodicCorners;
var source, padded: IImage<Byte>;
    padding: TImgPadding;
begin
  source := TImgUt.AsImage<Byte>([[Byte(1),2,3], [Byte(4),5,6]]);
  padding.Init(1, 1, 1, 1, ptPeriodic);

  padded := padding.Pad<Byte>(source);

  CheckPixels(padded, [6,4,5,6,4,
                       3,1,2,3,1,
                       6,4,5,6,4,
                       3,1,2,3,1]);
end;

procedure TImagePaddingTests.ReflectedCorners;
var source, padded: IImage<Byte>;
    padding: TImgPadding;
begin
  source := TImgUt.AsImage<Byte>([[Byte(1),2,3], [Byte(4),5,6]]);
  padding.Init(1, 1, 1, 1, ptReflected);

  padded := padding.Pad<Byte>(source);

  CheckPixels(padded, [5,4,5,6,5,
                       2,1,2,3,2,
                       5,4,5,6,5,
                       2,1,2,3,2]);
end;

procedure TImagePaddingTests.ReversedCorners;
var source, padded: IImage<Byte>;
    padding: TImgPadding;
begin
  source := TImgUt.AsImage<Byte>([[Byte(1),2,3], [Byte(4),5,6]]);
  padding.Init(1, 1, 1, 1, ptReversed);

  padded := padding.Pad<Byte>(source);

  CheckPixels(padded, [1,1,2,3,3,
                       1,1,2,3,3,
                       4,4,5,6,6,
                       4,4,5,6,6]);
end;

procedure TImagePaddingTests.TwoPixelReflections;
var source, padded: IImage<Byte>;
    padding: TImgPadding;
begin
  source := TImgUt.AsImage<Byte>([[Byte(1),2]]);
  padding.Init(0, 0, 5, 4, ptReflected);

  padded := padding.Pad<Byte>(source);

  CheckPixels(padded, [2,1,2,1,2, 1,2, 1,2,1,2]);

  padding.Init(0, 0, 5, 4, ptReversed);

  padded := padding.Pad<Byte>(source);

  CheckPixels(padded, [1,1,2,2,1, 1,2, 2,1,1,2]);
end;

initialization
  RegisterTest(TImagePaddingTests.Suite);

end.
