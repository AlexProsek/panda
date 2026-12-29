unit panda.Utils.Fpc.StrUtils;

{$mode DelphiUnicode}{$H+}

interface

uses
  Classes, SysUtils;

type
  TStringHelper = record helper for string
    function StartsWith(const Prefix: string): Boolean;
    function EndsWith(const Suffix: string): Boolean;
    /// <summary>Copies aLength characters from the zero-based aStartPos, using Copy's truncation rules.</summary>
    function Substring(aStartPos, aLength: Integer): string;
    /// <summary>Splits at any separator character, preserving empty fields and returning newly allocated strings.</summary>
    function Split(const aSeparators: array of Char): TArray<String>;
    /// <summary>Returns Self without trailing characters listed in aChars; does not change Self.</summary>
    function TrimRight(const aChars: array of Char): String;
  end;

implementation

function TStringHelper.StartsWith(const Prefix: string): Boolean;
begin
  Result := Copy(Self, 1, Length(Prefix)) = Prefix;
end;

function TStringHelper.EndsWith(const Suffix: string): Boolean;
begin
  Result := Copy(Self, Length(Self) - Length(Suffix) + 1, Length(Suffix)) = Suffix;
end;

function TStringHelper.Substring(aStartPos, aLength: Integer): string;
begin
  Result := Copy(Self, aStartPos + 1, aLength);
end;

function TStringHelper.Split(const aSeparators: array of Char): TArray<String>;
var I, J, first, count: Integer;
begin
  Result := nil;
  first := 1;
  count := 0;
  I := 1;
  while I <= Length(Self) do begin
    J := 0;
    while (J < Length(aSeparators)) and (Self[I] <> aSeparators[J]) do Inc(J);
    if J < Length(aSeparators) then begin
      SetLength(Result, count + 1);
      Result[count] := Copy(Self, first, I - first);
      Inc(count);
      first := I + 1;
    end;
    Inc(I);
  end;
  SetLength(Result, count + 1);
  Result[count] := Copy(Self, first, Length(Self) - first + 1);
end;

function TStringHelper.TrimRight(const aChars: array of Char): String;
var I, J: Integer;
begin
  I := Length(Self);
  while I > 0 do begin
    J := 0;
    while (J < Length(aChars)) and (Self[I] <> aChars[J]) do Inc(J);
    if J = Length(aChars) then Break;
    Dec(I);
  end;
  Result := Copy(Self, 1, I);
end;

end.

