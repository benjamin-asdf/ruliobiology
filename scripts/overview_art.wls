#!/usr/bin/env wolframscript
(* Stylistic overview pictures for the blog front page and series pages.
   Reads the cached sweep in out/ (scripts/lifetime_gaps.wls) and runs one short
   adaptive walk (seeded, a few seconds). Writes into posts/overview/:
   - spectrum.png: the lifetime spectrum of all symmetric k=2 r=2 rules, with
     the longest-lived organisms standing at their lifetime.
   - walk.png: one adaptive walk, fitness staircase with the organism of each step. *)

root = FileNameJoin[{DirectoryName[$InputFileName], ".."}];
outDir = FileNameJoin[{root, "posts", "overview"}];
Quiet@CreateDirectory[outDir];
Get[FileNameJoin[{root, "wl", "Ruliobiology.wl"}]];

paper = RGBColor["#fbf7ef"];
ink = RGBColor["#3b3430"];
amber = RGBColor["#e8a33d"];
rust = RGBColor["#c2410c"];
size = {1200, 630};

(* All drawing is in pixel coordinates of the final picture. *)
frame[prims_] := Graphics[prims, PlotRange -> {{0, size[[1]]}, {0, size[[2]]}},
  ImageSize -> size, Background -> paper, PlotRangePadding -> None];
paperize[img_] := ColorReplace[img, White -> paper, 0.02];
(* Organisms evenly spaced across the width; each joined by a thin line to its anchor point. *)
organismRow[orgs_, {x0_, x1_}, base_] := Table[
  With[{x = x0 + (i - 1) (x1 - x0)/Max[1, Length[orgs] - 1], o = orgs[[i]]},
   {{Opacity[0.45], ink, AbsoluteThickness[1], Dashing[{2, 4}], Line[{{x, base}, o["anchor"]}]},
    {ink, Disk[o["anchor"], 4]},
    Inset[paperize[o["img"]], {x, base + 8}, {Center, Bottom}, {Automatic, o["h"]}]}],
  {i, Length[orgs]}];

(* --- spectrum: how often each lifetime occurs, and who lives longest --- *)
lifes = Import[FileNameJoin[{root, "out", "sym-k2r2-seed-1.wxf"}]];
finite = Select[lifes, # < Infinity &];
counts = Tally[finite];
maxL = Max[finite];
maxC = Log10[1 + Max[counts[[All, 2]]]];
heroL = Take[Reverse@Union[finite], 5];
heroOuts[l_] := SymmetricOutcomes[IntegerDigits[First@FirstPosition[lifes, l] - 1, 2, 19], 2, 2];
lx[l_] := 60 + (size[[1]] - 120) l/maxL;
ly[c_] := 30 + 150 Log10[1 + c]/maxC;

spectrum = frame[{
   CapForm["Butt"], {ink, Opacity[0.7], AbsoluteThickness[3],
    Line[{{lx[#[[1]]], 30}, {lx[#[[1]]], ly[#[[2]]]}}] & /@ counts},
   organismRow[Table[<|"anchor" -> {lx[l], ly[Count[finite, l]]},
       "img" -> OrganismImage[heroOuts[l], 2, 2, l + 1, {1}, 240],
       "h" -> 170 + 210 (l - Min[heroL])/(Max[heroL] - Min[heroL])|>, {l, Reverse@heroL}],
    {170, size[[1]] - 170}, 215]}];
Export[FileNameJoin[{outDir, "spectrum.png"}], spectrum, ImageResolution -> 144];

(* --- adaptive walk: lifetime staircase of one run, with the organism at some steps --- *)
SeedRandom[2];
{k, r, n, cap} = {4, 1, 3000, 150};
run = AdaptiveRun[k, r, n, With[{l = Lifetime[#, k, r, cap]}, If[l === Infinity, -Infinity, l]] &];
hist = run["History"];
top = Max[hist[[All, 2]]];
span = 1.1 Last[hist][[1]];
wx[i_] := 60 + (size[[1]] - 120) Min[i, span]/span;
wy[f_] := 40 + 170 f/top;
stair = Flatten[Partition[Join[{{0, 0}}, hist[[All, 1 ;; 2]], {{n, top}}], 2, 1] /.
     {{a_, b_}, {c_, _}} :> {{a, b}, {c, b}}, 1];
picked = hist[[Union@Round@Subdivide[1, Length[hist], Min[5, Length[hist] - 1]]]];

walk = frame[{
   {rust, AbsoluteThickness[5], CapForm["Round"], JoinForm["Round"], Line[{wx[#[[1]]], wy[#[[2]]]} & /@ stair]},
   organismRow[Table[<|"anchor" -> {wx[p[[1]]], wy[p[[2]]]},
       "img" -> OrganismImage[p[[3]], k, r, p[[2]] + 1, {1}, 240],
       "h" -> 120 + 230 p[[2]]/top|>, {p, picked}], {150, size[[1]] - 150}, 245]}];
Export[FileNameJoin[{outDir, "walk.png"}], walk, ImageResolution -> 144];
Print["walk steps: ", Length[hist], ", final lifetime: ", run["Fitness"]];
