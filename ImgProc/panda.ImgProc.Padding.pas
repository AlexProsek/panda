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
  private
    class function PaddingIndex(aIndex, aSize: NativeInt;
      aType: TImgPaddingType): NativeInt; static;
    class procedure FillConstant<T>(aDst: PByte; aCount: NativeInt; const aValue: T); static;
    class procedure FillBorder<T>(aSrc, aDst: PByte;
      aStart, aCount, aW: NativeInt; aType: TImgPaddingType); static;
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

class function TImgPadding.PaddingIndex(aIndex, aSize: NativeInt;
  aType: TImgPaddingType): NativeInt;
var period: NativeInt;
begin
  if aSize = 1 then exit(0);
  case aType of
    ptFixed:
      if aIndex < 0 then
        exit(0)
      else
        exit(aSize - 1);
    ptPeriodic:   period := aSize;
    ptReflected:  period := 2 * (aSize - 1);
    ptReversed:   period := 2 * aSize;
  else
    Assert(False);
    exit(0);
  end;

  Result := aIndex mod period;
  if Result < 0 then Inc(Result, period);

  if Result >= aSize then begin
    if aType = ptReflected then
      Result := period - Result
    else
      Result := period - Result - 1;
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

class procedure TImgPadding.FillConstant<T>(aDst: PByte;
  aCount: NativeInt; const aValue: T);
var dst, dstEnd: ^T;
begin
  dst := Pointer(aDst);
  dstEnd := dst;
  Inc(dstEnd, aCount);
  while dst <> dstEnd do begin
    dst^ := aValue;
    Inc(dst);
  end;
end;

class procedure TImgPadding.FillBorder<T>(aSrc, aDst: PByte;
  aStart, aCount, aW: NativeInt; aType: TImgPaddingType);
var period, phase, count, idx: NativeInt;
    src, dst, dstEnd: ^T;
begin
  if aCount = 0 then exit;
  if (aType = ptFixed) or (aW = 1) then begin
    idx := PaddingIndex(aStart, aW, aType);
    src := Pointer(aSrc + idx * SizeOf(T));
    FillConstant<T>(aDst, aCount, src^);
    exit;
  end;

  case aType of
    ptPeriodic: period := aW;
    ptReflected: period := 2 * (aW - 1);
    ptReversed: period := 2 * aW;
  else
    Assert(False);
    exit;
  end;

  phase := aStart mod period;
  if phase < 0 then Inc(phase, period);

  dst := Pointer(aDst);
  while aCount > 0 do begin
    if phase < aW then begin
      idx := phase;
      count := aW - phase;
    end else begin
      count := period - phase;
      idx := count;
      if aType = ptReversed then Dec(idx);
    end;
    if count > aCount then count := aCount;
    src := Pointer(aSrc + idx * SizeOf(T));
    dstEnd := dst;
    Inc(dstEnd, count);
    if phase < aW then begin
      Move(src^, dst^, count * SizeOf(T));
      dst := dstEnd;
    end else
      while dst <> dstEnd do begin
        dst^ := src^;
        Inc(dst);
        Dec(src);
      end;
    Inc(phase, count);
    if phase = period then phase := 0;
    Dec(aCount, count);
  end;
end;

procedure TImgPadding.Fill<T>(const aDst: IImage<T>);
begin
  Fill<T>(aDst, Default(T));
end;

procedure TImgPadding.Fill<T>(const aDst: IImage<T>; const aValue: T);
var w, h, stride, rowBytes, y, idx: NativeInt;
    first, row, interior: PByte;
begin
  Assert(Assigned(aDst));
  Assert((Top >= 0) and (Bottom >= 0) and (Left >= 0) and (Right >= 0));

  w := aDst.Width - Left - Right;
  h := aDst.Height - Top - Bottom;
  Assert((w > 0) and (h > 0));

  stride := aDst.WidthStep;
  rowBytes := aDst.Width * SizeOf(T);
  first := aDst.Data + Top * stride;
  row := first;
  if PaddingType = ptConstant then begin
    for y := 0 to h - 1 do begin
      FillConstant<T>(row, Left, aValue);
      FillConstant<T>(row + (Left + w) * SizeOf(T), Right, aValue);
      Inc(row, stride);
    end;
    row := aDst.Data;
    for y := 0 to Top - 1 do begin
      FillConstant<T>(row, aDst.Width, aValue);
      Inc(row, stride);
    end;
    row := first + h * stride;
    for y := 0 to Bottom - 1 do begin
      FillConstant<T>(row, aDst.Width, aValue);
      Inc(row, stride);
    end;
  end else begin
    for y := 0 to h - 1 do begin
      interior := row + Left * SizeOf(T);
      FillBorder<T>(interior, row, -Left, Left, w, PaddingType);
      FillBorder<T>(interior, interior + w * SizeOf(T), w, Right, w, PaddingType);
      Inc(row, stride);
    end;
    row := aDst.Data;
    for y := 0 to Top - 1 do begin
      idx := PaddingIndex(y - Top, h, PaddingType);
      Move((first + idx * stride)^, row^, rowBytes);
      Inc(row, stride);
    end;
    row := first + h * stride;
    for y := 0 to Bottom - 1 do begin
      idx := PaddingIndex(h + y, h, PaddingType);
      Move((first + idx * stride)^, row^, rowBytes);
      Inc(row, stride);
    end;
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
