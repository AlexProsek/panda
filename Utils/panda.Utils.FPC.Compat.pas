unit panda.Utils.FPC.Compat;

{$mode delphiunicode}{$H+}

interface

type
  /// <summary>FPC callbacks bind an object method; captured anonymous functions are not supported.</summary>
  TFunc<TResult> = function: TResult of object;
  TFunc<T, TResult> = function (aValue: T): TResult of object;
  TFunc<T1, T2, TResult> = function (aValue1: T1; aValue2: T2): TResult of object;

implementation

end.
