(*
  Generate independent references at exact binary Double inputs.
  wolframscript -file SpecialFunctionsReference.wls > SpecialFunctionsReference.json 
*)

orders = {0, 1, 2, 10, 40, 100, 300};
arguments = {0.00001, 0.5, 1., 3.75, 10., 49.99, 50., 50.01, 100., 200., 1000.};

rows = Flatten[
  Table[
    With[{z = Rationalize[x, 0]},
      {n, x, If[x < 710., N[BesselI[n, z], 17], 0.], N[Exp[-z] BesselI[n, z], 17]}], 
    {n, orders}, {x, arguments}
  ],
1];

Print[ExportString[<|"version" -> $Version, "values" -> rows|>, "RawJSON"]];
