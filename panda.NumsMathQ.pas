unit panda.NumsMathQ;

interface

uses
    panda.Nums
  , panda.NumsQP
  ;

function qMax(const A, B: TReal128): TReal128; inline;

function qcIsClose(const A, B: TCmplx256; const aTol, rTol: Double): Boolean; overload; inline;
function qcIsClose(const A, B: TCmplx256; const aTol, rTol: TReal128): Boolean; overload; inline;

const
  cPiF128: TReal128 = (fLimbs: ($8469898CC51701B8, $4000921FB54442D1));

implementation

function qMax(const A, B: TReal128): TReal128;
begin
  if A >= B then
    Result := A
  else
    Result := B;
end;

function qcIsClose(const A, B: TCmplx256; const aTol, rTol: Double): Boolean;
begin
  Result := (A - B).Abs <= (TReal128(aTol) + TReal128(rTol) * qMax(A.Abs, B.Abs));
end;

function qcIsClose(const A, B: TCmplx256; const aTol, rTol: TReal128): Boolean;
begin
  Result := (A - B).Abs <= (aTol + rTol * qMax(A.Abs, B.Abs));
end;

end.
