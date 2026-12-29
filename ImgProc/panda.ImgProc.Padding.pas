unit panda.ImgProc.Padding;

interface

uses
    panda.ImgProc.Types
  , panda.ImgProc.Images
  ;

type
  /// <summary>Boundary extension applied independently to both image axes.</summary>
  TImgPaddingType = (
    ptFixed,     // Repeat the nearest boundary pixel.
    ptConstant,  // Fill with the supplied pixel value.
    ptPeriodic,  // Repeat the complete interior.
    ptReflected, // Reflect without repeating boundary pixels.
    ptReversed   // Reflect with repeated boundary pixels.
  );

  /// <summary>Reusable padding configuration for nonempty images of unmanaged
  /// pixels. Initialize with Init or assign every configuration field.</summary>
  TImgPadding = record
  private type
    TPeriodicRuns = record
      Start, First, Repeats, Last: NativeInt;
      procedure Init(aStart, aCount, aSize: NativeInt);
    end;

    TMirrorRuns = record
      FirstForwardStart, FirstForward, FirstReverseStart, FirstReverse: NativeInt;
      Repeats, LastForward, LastReverse: NativeInt;
      procedure Init(aStart, aCount, aSize, aReverseCount, aReverseStart: NativeInt);
    end;

    TPaddingLoops = class
    public
      class procedure CopyRows(aSrc, aDst: PByte; aCount, aSrcStride, aDstStride,
        aRowBytes: NativeInt); static;
      class procedure CopyPeriodicColumns(aSrc, aDst: PByte; aH, aStride, aItemSize,
        aW: NativeInt; const aRuns: TPeriodicRuns); static;
      class procedure CopyPeriodicRows(aSrc, aDst: PByte; aH, aStride, aRowBytes: NativeInt;
        const aRuns: TPeriodicRuns); static;
      class procedure CopyMirrorRows(aSrc, aDst: PByte; aH, aStride, aRowBytes,
        aReverseCount, aReverseStart: NativeInt; const aRuns: TMirrorRuns); static;
      class procedure FillFixedColumns<T>(aRow: PByte; aH, aStride, aLeft, aW, aRight: NativeInt); static;
      class procedure FillConstantColumns<T>(aRow: PByte; aH, aStride, aLeft, aW,
        aRight: NativeInt; const aValue: T); static;
      class procedure FillConstantRows<T>(aRow: PByte; aCount, aStride, aW: NativeInt;
        const aValue: T); static;
      class procedure CopyReverseColumns<T>(aSrc, aDst: PByte; aH, aStride,
        aCount: NativeInt); static;
      class procedure CopyMirrorColumns<T>(aSrc, aDst: PByte; aH, aStride, aW,
        aReverseCount, aReverseStart: NativeInt; const aRuns: TMirrorRuns); static;
      class procedure FillMirror<T>(const aDst: IImage<T>; aTop, aBottom, aLeft, aRight,
        aSkipEdges: NativeInt); static;
    end;
  private
    procedure FillFixed<T>(const aDst: IImage<T>);
    procedure FillConstant<T>(const aDst: IImage<T>; const aValue: T);
    procedure FillPeriodic<T>(const aDst: IImage<T>);
    procedure FillReflected<T>(const aDst: IImage<T>);
    procedure FillReversed<T>(const aDst: IImage<T>);
  public
    /// <summary>Nonnegative border widths, in pixels.</summary>
    Top, Bottom, Left, Right: NativeInt;
    /// <summary>One extension method for all borders and corners.</summary>
    PaddingType: TImgPaddingType;

    /// <summary>Assigns all configuration fields. May be called again to
    /// reconfigure the record. Border widths must be nonnegative.</summary>
    procedure Init(aTop, aBottom, aLeft, aRight: NativeInt;
      aPaddingType: TImgPaddingType = ptFixed);
    /// <summary>Copies a nonempty image into independent storage and fills its
    /// borders. Constant padding uses Default(T). Supports padded and negative
    /// source row strides, including zero borders.</summary>
    function Pad<T>(const aSrc: IImage<T>): IImage<T>; overload;
    /// <summary>Copies and pads aSource. aValue is a complete pixel value used
    /// only by ptConstant. Other behavior is the same as the overload without
    /// aValue.</summary>
    function Pad<T>(const aSrc: IImage<T>; const aValue: T): IImage<T>; overload;
    /// <summary>Fills the borders of aDestination without changing its initialized
    /// nonempty interior. Constant padding uses Default(T). Supports padded and
    /// negative row strides. Zero borders leave the image unchanged.</summary>
    procedure Fill<T>(const aDst: IImage<T>); overload;
    /// <summary>Fills the borders of aDestination. aValue is a complete pixel
    /// value used only by ptConstant. Other behavior is the same as the overload
    /// without aValue. Borders may exceed the interior dimensions; singleton
    /// axes always select their sole pixel for nonconstant padding.</summary>
    procedure Fill<T>(const aDst: IImage<T>; const aValue: T); overload;
  end;

implementation

procedure TImgPadding.TPeriodicRuns.Init(aStart, aCount, aSize: NativeInt);
begin
  Start := aStart mod aSize;
  if Start < 0 then Inc(Start, aSize);
  First := aSize - Start;
  if First > aCount then First := aCount;
  Repeats := (aCount - First) div aSize;
  Last := (aCount - First) mod aSize;
end;

procedure TImgPadding.TMirrorRuns.Init(aStart, aCount, aSize, aReverseCount, aReverseStart: NativeInt);
var period, phase, firstCount, remaining: NativeInt;
begin
  period := aSize + aReverseCount;
  phase := aStart mod period;
  if phase < 0 then Inc(phase, period);
  firstCount := period - phase;
  if firstCount > aCount then firstCount := aCount;
  FirstForwardStart := phase;
  FirstForward := aSize - phase;
  if FirstForward < 0 then begin
    FirstForward := 0;
    FirstForwardStart := 0;
  end;
  if FirstForward > firstCount then FirstForward := firstCount;
  FirstReverse := firstCount - FirstForward;
  FirstReverseStart := aReverseStart;
  if phase > aSize then Dec(FirstReverseStart, phase - aSize);
  if FirstReverse = 0 then FirstReverseStart := 0;
  remaining := aCount - firstCount;
  Repeats := remaining div period;
  remaining := remaining mod period;
  LastForward := remaining;
  if LastForward > aSize then LastForward := aSize;
  LastReverse := remaining - LastForward;
end;

class procedure TImgPadding.TPaddingLoops.CopyRows(aSrc, aDst: PByte; aCount, aSrcStride, aDstStride,
  aRowBytes: NativeInt);
var dstEnd: PByte;
begin
  dstEnd := aDst + aCount * aDstStride;
  while aDst <> dstEnd do begin
    Move(aSrc^, aDst^, aRowBytes);
    Inc(aSrc, aSrcStride);
    Inc(aDst, aDstStride);
  end;
end;

class procedure TImgPadding.TPaddingLoops.FillFixedColumns<T>(aRow: PByte; aH, aStride, aLeft, aW, aRight: NativeInt);
var rowEnd: PByte;
    src, dst, dstEnd: ^T;
begin
  rowEnd := aRow + aH * aStride;
  while aRow <> rowEnd do begin
    src := Pointer(aRow + aLeft * SizeOf(T));
    dst := Pointer(aRow);
    dstEnd := src;
    while dst <> dstEnd do begin
      dst^ := src^;
      Inc(dst);
    end;
    Inc(src, aW - 1);
    dst := src;
    Inc(dst);
    dstEnd := dst;
    Inc(dstEnd, aRight);
    while dst <> dstEnd do begin
      dst^ := src^;
      Inc(dst);
    end;
    Inc(aRow, aStride);
  end;
end;

class procedure TImgPadding.TPaddingLoops.FillConstantColumns<T>(aRow: PByte; aH, aStride, aLeft, aW,
  aRight: NativeInt; const aValue: T);
var rowEnd: PByte;
    dst, dstEnd: ^T;
begin
  rowEnd := aRow + aH * aStride;
  while aRow <> rowEnd do begin
    dst := Pointer(aRow);
    dstEnd := dst;
    Inc(dstEnd, aLeft);
    while dst <> dstEnd do begin
      dst^ := aValue;
      Inc(dst);
    end;
    Inc(dst, aW);
    dstEnd := dst;
    Inc(dstEnd, aRight);
    while dst <> dstEnd do begin
      dst^ := aValue;
      Inc(dst);
    end;
    Inc(aRow, aStride);
  end;
end;

class procedure TImgPadding.TPaddingLoops.FillConstantRows<T>(aRow: PByte; aCount, aStride, aW: NativeInt;
  const aValue: T);
var dst, dstEnd: ^T;
begin
  if aCount = 0 then exit;
  dst := Pointer(aRow);
  dstEnd := dst;
  Inc(dstEnd, aW);
  while dst <> dstEnd do begin
    dst^ := aValue;
    Inc(dst);
  end;
  TPaddingLoops.CopyRows(aRow, aRow + aStride, aCount - 1, 0, aStride, aW * SizeOf(T));
end;

class procedure TImgPadding.TPaddingLoops.CopyPeriodicColumns(aSrc, aDst: PByte; aH, aStride, aItemSize,
  aW: NativeInt; const aRuns: TPeriodicRuns);
var repeats: NativeInt;
begin
  if aRuns.First <> 0 then
    TPaddingLoops.CopyRows(aSrc + aRuns.Start * aItemSize, aDst, aH, aStride, aStride, aRuns.First * aItemSize);
  Inc(aDst, aRuns.First * aItemSize);
  repeats := aRuns.Repeats;
  while repeats <> 0 do begin
    TPaddingLoops.CopyRows(aSrc, aDst, aH, aStride, aStride, aW * aItemSize);
    Inc(aDst, aW * aItemSize);
    Dec(repeats);
  end;
  if aRuns.Last <> 0 then
    TPaddingLoops.CopyRows(aSrc, aDst, aH, aStride, aStride, aRuns.Last * aItemSize);
end;

class procedure TImgPadding.TPaddingLoops.CopyPeriodicRows(aSrc, aDst: PByte; aH, aStride, aRowBytes: NativeInt;
  const aRuns: TPeriodicRuns);
var repeats: NativeInt;
begin
  TPaddingLoops.CopyRows(aSrc + aRuns.Start * aStride, aDst, aRuns.First, aStride, aStride, aRowBytes);
  Inc(aDst, aRuns.First * aStride);
  repeats := aRuns.Repeats;
  while repeats <> 0 do begin
    TPaddingLoops.CopyRows(aSrc, aDst, aH, aStride, aStride, aRowBytes);
    Inc(aDst, aH * aStride);
    Dec(repeats);
  end;
  TPaddingLoops.CopyRows(aSrc, aDst, aRuns.Last, aStride, aStride, aRowBytes);
end;

class procedure TImgPadding.TPaddingLoops.CopyReverseColumns<T>(aSrc, aDst: PByte;
  aH, aStride, aCount: NativeInt);
var rowEnd: PByte;
    src, dst, dstEnd: ^T;
begin
  rowEnd := aDst + aH * aStride;
  while aDst <> rowEnd do begin
    src := Pointer(aSrc);
    dst := Pointer(aDst);
    dstEnd := dst;
    Inc(dstEnd, aCount);
    while dst <> dstEnd do begin
      dst^ := src^;
      Inc(dst);
      Dec(src);
    end;
    Inc(aSrc, aStride);
    Inc(aDst, aStride);
  end;
end;

class procedure TImgPadding.TPaddingLoops.CopyMirrorColumns<T>(aSrc, aDst: PByte; aH, aStride, aW,
  aReverseCount, aReverseStart: NativeInt; const aRuns: TMirrorRuns);
var repeats: NativeInt;
begin
  if aRuns.FirstForward <> 0 then
    TPaddingLoops.CopyRows(aSrc + aRuns.FirstForwardStart * SizeOf(T), aDst,
      aH, aStride, aStride, aRuns.FirstForward * SizeOf(T));
  Inc(aDst, aRuns.FirstForward * SizeOf(T));
  if aRuns.FirstReverse <> 0 then
    TPaddingLoops.CopyReverseColumns<T>(aSrc + aRuns.FirstReverseStart * SizeOf(T),
      aDst, aH, aStride, aRuns.FirstReverse);
  Inc(aDst, aRuns.FirstReverse * SizeOf(T));
  repeats := aRuns.Repeats;
  while repeats <> 0 do begin
    TPaddingLoops.CopyRows(aSrc, aDst, aH, aStride, aStride, aW * SizeOf(T));
    Inc(aDst, aW * SizeOf(T));
    TPaddingLoops.CopyReverseColumns<T>(aSrc + aReverseStart * SizeOf(T),
      aDst, aH, aStride, aReverseCount);
    Inc(aDst, aReverseCount * SizeOf(T));
    Dec(repeats);
  end;
  if aRuns.LastForward <> 0 then
    TPaddingLoops.CopyRows(aSrc, aDst, aH, aStride, aStride, aRuns.LastForward * SizeOf(T));
  Inc(aDst, aRuns.LastForward * SizeOf(T));
  if aRuns.LastReverse <> 0 then
    TPaddingLoops.CopyReverseColumns<T>(aSrc + aReverseStart * SizeOf(T),
      aDst, aH, aStride, aRuns.LastReverse);
end;

class procedure TImgPadding.TPaddingLoops.CopyMirrorRows(aSrc, aDst: PByte; aH, aStride, aRowBytes,
  aReverseCount, aReverseStart: NativeInt; const aRuns: TMirrorRuns);
var repeats: NativeInt;
begin
  TPaddingLoops.CopyRows(aSrc + aRuns.FirstForwardStart * aStride, aDst, aRuns.FirstForward,
    aStride, aStride, aRowBytes);
  Inc(aDst, aRuns.FirstForward * aStride);
  TPaddingLoops.CopyRows(aSrc + aRuns.FirstReverseStart * aStride, aDst, aRuns.FirstReverse,
    -aStride, aStride, aRowBytes);
  Inc(aDst, aRuns.FirstReverse * aStride);
  repeats := aRuns.Repeats;
  while repeats <> 0 do begin
    TPaddingLoops.CopyRows(aSrc, aDst, aH, aStride, aStride, aRowBytes);
    Inc(aDst, aH * aStride);
    TPaddingLoops.CopyRows(aSrc + aReverseStart * aStride, aDst, aReverseCount,
      -aStride, aStride, aRowBytes);
    Inc(aDst, aReverseCount * aStride);
    Dec(repeats);
  end;
  TPaddingLoops.CopyRows(aSrc, aDst, aRuns.LastForward, aStride, aStride, aRowBytes);
  Inc(aDst, aRuns.LastForward * aStride);
  TPaddingLoops.CopyRows(aSrc + aReverseStart * aStride, aDst, aRuns.LastReverse,
    -aStride, aStride, aRowBytes);
end;

class procedure TImgPadding.TPaddingLoops.FillMirror<T>(const aDst: IImage<T>; aTop, aBottom, aLeft, aRight,
  aSkipEdges: NativeInt);
var w, h, stride, rowBytes, reverseCount, reverseStart: NativeInt;
    first, interior: PByte;
    runs: TMirrorRuns;
begin
  w := aDst.Width - aLeft - aRight;
  h := aDst.Height - aTop - aBottom;
  stride := aDst.WidthStep;
  rowBytes := aDst.Width * SizeOf(T);
  first := aDst.Data + aTop * stride;
  interior := first + aLeft * SizeOf(T);
  if (aLeft <> 0) or (aRight <> 0) then begin
    if w = 1 then
      TPaddingLoops.FillFixedColumns<T>(first, h, stride, aLeft, w, aRight)
    else begin
      reverseCount := w - 2 * aSkipEdges;
      reverseStart := w - 1 - aSkipEdges;
      if aLeft <> 0 then begin
        runs.Init(-aLeft, aLeft, w, reverseCount, reverseStart);
        TPaddingLoops.CopyMirrorColumns<T>(interior, first, h, stride, w, reverseCount, reverseStart, runs);
      end;
      if aRight <> 0 then begin
        runs.Init(w, aRight, w, reverseCount, reverseStart);
        TPaddingLoops.CopyMirrorColumns<T>(interior, interior + w * SizeOf(T), h, stride, w,
          reverseCount, reverseStart, runs);
      end;
    end;
  end;
  if h = 1 then begin
    TPaddingLoops.CopyRows(first, aDst.Data, aTop, 0, stride, rowBytes);
    TPaddingLoops.CopyRows(first, first + stride, aBottom, 0, stride, rowBytes);
  end else begin
    reverseCount := h - 2 * aSkipEdges;
    reverseStart := h - 1 - aSkipEdges;
    if aTop <> 0 then begin
      runs.Init(-aTop, aTop, h, reverseCount, reverseStart);
      TPaddingLoops.CopyMirrorRows(first, aDst.Data, h, stride, rowBytes, reverseCount, reverseStart, runs);
    end;
    if aBottom <> 0 then begin
      runs.Init(h, aBottom, h, reverseCount, reverseStart);
      TPaddingLoops.CopyMirrorRows(first, first + h * stride, h, stride, rowBytes,
        reverseCount, reverseStart, runs);
    end;
  end;
end;

procedure TImgPadding.Init(aTop, aBottom, aLeft, aRight: NativeInt;
  aPaddingType: TImgPaddingType);
begin
  Assert((aTop >= 0) and (aBottom >= 0) and (aLeft >= 0) and (aRight >= 0));
  Top := aTop;
  Bottom := aBottom;
  Left := aLeft;
  Right := aRight;
  PaddingType := aPaddingType;
end;

procedure TImgPadding.FillFixed<T>(const aDst: IImage<T>);
var w, h, stride, rowBytes: NativeInt;
    first: PByte;
begin
  w := aDst.Width - Left - Right;
  h := aDst.Height - Top - Bottom;
  stride := aDst.WidthStep;
  rowBytes := aDst.Width * SizeOf(T);
  first := aDst.Data + Top * stride;
  if (Left <> 0) or (Right <> 0) then
    TPaddingLoops.FillFixedColumns<T>(first, h, stride, Left, w, Right);
  TPaddingLoops.CopyRows(first, aDst.Data, Top, 0, stride, rowBytes);
  TPaddingLoops.CopyRows(first + (h - 1) * stride, first + h * stride, Bottom, 0, stride, rowBytes);
end;

procedure TImgPadding.FillConstant<T>(const aDst: IImage<T>; const aValue: T);
var w, h, stride: NativeInt;
    first: PByte;
begin
  w := aDst.Width - Left - Right;
  h := aDst.Height - Top - Bottom;
  stride := aDst.WidthStep;
  first := aDst.Data + Top * stride;
  if (Left <> 0) or (Right <> 0) then
    TPaddingLoops.FillConstantColumns<T>(first, h, stride, Left, w, Right, aValue);
  TPaddingLoops.FillConstantRows<T>(aDst.Data, Top, stride, aDst.Width, aValue);
  TPaddingLoops.FillConstantRows<T>(first + h * stride, Bottom, stride, aDst.Width, aValue);
end;

procedure TImgPadding.FillPeriodic<T>(const aDst: IImage<T>);
var w, h, stride, rowBytes: NativeInt;
    first, interior: PByte;
    runs: TPeriodicRuns;
begin
  w := aDst.Width - Left - Right;
  h := aDst.Height - Top - Bottom;
  stride := aDst.WidthStep;
  rowBytes := aDst.Width * SizeOf(T);
  first := aDst.Data + Top * stride;
  interior := first + Left * SizeOf(T);
  if (Left <> 0) or (Right <> 0) then begin
    if w = 1 then
      TPaddingLoops.FillFixedColumns<T>(first, h, stride, Left, w, Right)
    else begin
      if Left <> 0 then begin
        runs.Init(-Left, Left, w);
        TPaddingLoops.CopyPeriodicColumns(interior, first, h, stride, SizeOf(T), w, runs);
      end;
      if Right <> 0 then begin
        runs.Init(w, Right, w);
        TPaddingLoops.CopyPeriodicColumns(interior, interior + w * SizeOf(T), h, stride, SizeOf(T), w, runs);
      end;
    end;
  end;
  if h = 1 then begin
    TPaddingLoops.CopyRows(first, aDst.Data, Top, 0, stride, rowBytes);
    TPaddingLoops.CopyRows(first, first + stride, Bottom, 0, stride, rowBytes);
  end else begin
    if Top <> 0 then begin
      runs.Init(-Top, Top, h);
      TPaddingLoops.CopyPeriodicRows(first, aDst.Data, h, stride, rowBytes, runs);
    end;
    if Bottom <> 0 then begin
      runs.Init(h, Bottom, h);
      TPaddingLoops.CopyPeriodicRows(first, first + h * stride, h, stride, rowBytes, runs);
    end;
  end;
end;

procedure TImgPadding.FillReflected<T>(const aDst: IImage<T>);
begin
  TPaddingLoops.FillMirror<T>(aDst, Top, Bottom, Left, Right, 1);
end;

procedure TImgPadding.FillReversed<T>(const aDst: IImage<T>);
begin
  TPaddingLoops.FillMirror<T>(aDst, Top, Bottom, Left, Right, 0);
end;

procedure TImgPadding.Fill<T>(const aDst: IImage<T>);
begin
  Fill<T>(aDst, Default(T));
end;

procedure TImgPadding.Fill<T>(const aDst: IImage<T>; const aValue: T);
begin
  Assert(Assigned(aDst));
  Assert((Top >= 0) and (Bottom >= 0) and (Left >= 0) and (Right >= 0));
  Assert((aDst.Width > Left + Right) and (aDst.Height > Top + Bottom));
  if (Top = 0) and (Bottom = 0) and (Left = 0) and (Right = 0) then exit;
  case PaddingType of
    ptFixed: FillFixed<T>(aDst);
    ptConstant: FillConstant<T>(aDst, aValue);
    ptPeriodic: FillPeriodic<T>(aDst);
    ptReflected: FillReflected<T>(aDst);
    ptReversed: FillReversed<T>(aDst);
  else
    Assert(False);
  end;
end;


function TImgPadding.Pad<T>(const aSrc: IImage<T>): IImage<T>;
begin
  Result := Pad<T>(aSrc, Default(T));
end;

function TImgPadding.Pad<T>(const aSrc: IImage<T>; const aValue: T): IImage<T>;
var src, dst: PByte;
    w, h, srcWs, dstWs, y: NativeInt;
begin
  Assert(Assigned(aSrc));
  Assert((Top >= 0) and (Bottom >= 0) and (Left >= 0) and (Right >= 0));

  w := aSrc.Width;
  h := aSrc.Height;
  Assert((w > 0) and (h > 0));

  Result := TNDAImg<T>.Create(w + Left + Right, h + Top + Bottom);
  src := aSrc.Data;
  srcWs := aSrc.WidthStep;
  dstWs := Result.WidthStep;
  dst := Result.Data + Top * dstWs + Left * SizeOf(T);
  for y := 0 to h - 1 do begin
    Move(src^, dst^, w * SizeOf(T));
    Inc(src, srcWs);
    Inc(dst, dstWs);
  end;
  Fill<T>(Result, aValue);
end;

end.
