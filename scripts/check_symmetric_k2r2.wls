#!/usr/bin/env wolframscript
(* Reproduce Wolfram's count: symmetric k=2 r=2 → 77,624 finite-lifetime rules, max lifetime 65. *)
Get[FileNameJoin[{DirectoryName[$InputFileName], "..", "wl", "Ruliobiology.wl"}]];
LaunchKernels[8];
ParallelEvaluate[Get[FileNameJoin[{Directory[], "wl", "Ruliobiology.wl"}]]];
nfree = Length[SymmetricClasses[2, 2]] - 1;
Print["free bits: ", nfree];
t = AbsoluteTiming[
  lifes = ParallelTable[Lifetime[SymmetricOutcomes[IntegerDigits[i, 2, nfree], 2, 2], 2, 2, 100],
    {i, 0, 2^nfree - 1}, Method -> "CoarsestGrained"]][[1]];
fin = Select[lifes, # < Infinity &];
Print["seconds: ", Round[t]];
Print["finite: ", Length[fin], "  max: ", Max[fin]];
Export[FileNameJoin[{Directory[], "out", "symmetric-k2r2-lifetimes.wxf"}], lifes];
