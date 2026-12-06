#!/usr/bin/env wolframscript
(* Missing lifetimes in symmetric k=2 r=2 for several seeds; caches results in out/. *)
Get[FileNameJoin[{Directory[], "wl", "Ruliobiology.wl"}]];
LaunchKernels[8];
ParallelEvaluate[Get[FileNameJoin[{Directory[], "wl", "Ruliobiology.wl"}]]];
nfree = 19;
seeds = {{1}, {1, 1}};
res = Association@Table[
   file = FileNameJoin[{Directory[], "out", "sym-k2r2-seed-" <> StringJoin[ToString /@ s] <> ".wxf"}];
   lifes = If[FileExistsQ[file], Import[file],
     With[{l = ParallelTable[Lifetime[SymmetricOutcomes[IntegerDigits[i, 2, nfree], 2, 2], 2, 2, 120, s],
         {i, 0, 2^nfree - 1}, Method -> "CoarsestGrained"]}, Export[file, l]; l]];
   fin = Select[lifes, # < Infinity &];
   s -> <|"finite" -> Length[fin], "max" -> Max[fin], "missing" -> Complement[Range[Max[fin]], Union[fin]]|>,
   {s, seeds}];
Do[Print[k, " ", res[k]], {k, Keys[res]}];
