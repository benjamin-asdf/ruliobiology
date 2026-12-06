(* ::Package:: *)
(* Minimal model of biological evolution, after Wolfram (May 2024):
   genotype = 1D CA rule, phenotype = pattern from a seed, fitness = lifetime. *)

BeginPackage["Ruliobiology`"];

RuleCode::usage = "RuleCode[outs, k] gives the rule number for outcome list outs (case index 1 = all-zero neighborhood).";
Lifetime::usage = "Lifetime[outs, k, r, cap, seed] gives the number of steps until the pattern dies, or Infinity.";
SymmetricOutcomes::usage = "SymmetricOutcomes[bits, k, r] expands free outcomes for left-right symmetric rules.";
SymmetricClasses::usage = "SymmetricClasses[k, r] lists the classes of mirror-equivalent neighborhoods (all-zero first).";
AdaptiveRun::usage = "AdaptiveRun[k, r, steps, fitness] runs single-point-mutation adaptive evolution from the null rule.";
ExactTargetRun::usage = "ExactTargetRun[k, r, target, steps, cap] evolves toward lifetime exactly target; returns target, first step hitting it (Null if never), final lifetime and outcomes.";
OrganismImage::usage = "OrganismImage[outs, k, r, t, seed, width] gives a crisp raster of the pattern: every cell is an exact square block of pixels, scaled to about width pixels.";
OrganismDataURI::usage = "OrganismDataURI[outs, k, r, t, seed, width] gives OrganismImage as a data:image/png;base64 URI.";
PatternPlot::usage ="PatternPlot[outs, k, r, t] plots the pattern grown from a single cell.";

Begin["`Private`"];

(* CellularAutomaton numbers cases from the highest neighborhood down:
   digit i of the rule number is the outcome of neighborhood value i. *)
RuleCode[outs_List, k_] := FromDigits[Reverse[outs], k];

neighborhood[i_, k_, r_] := IntegerDigits[i, k, 2 r + 1];

SymmetricClasses[k_, r_] := SymmetricClasses[k, r] =
  GatherBy[Range[0, k^(2 r + 1) - 1],
    Sort[{FromDigits[neighborhood[#, k, r], k],
          FromDigits[Reverse@neighborhood[#, k, r], k]}] &];

SymmetricOutcomes[free_List, k_, r_] := Module[{cls = SymmetricClasses[k, r], outs},
  outs = ConstantArray[0, k^(2 r + 1)];
  MapThread[(outs[[#1 + 1]] = #2) &,
    {cls[[2 ;;]], free}];
  outs];

Lifetime[outs_List, k_, r_, cap_ : 1000, seed_ : {1}] := Module[{rows, pos},
  rows = CellularAutomaton[{RuleCode[outs, k], k, r}, {seed, 0}, {{0, cap}, All}];
  pos = FirstPosition[rows, row_ /; Max[row] == 0, None, {1}, Heads -> False];
  If[pos === None, Infinity, First[pos] - 1]];

PatternPlot[outs_List, k_, r_, t_, seed_ : {1}] :=
  ArrayPlot[CellularAutomaton[{RuleCode[outs, k], k, r}, {seed, 0}, {{0, t}, All}],
    ColorRules -> {0 -> White, 1 -> RGBColor["#e8a33d"], 2 -> RGBColor["#c2410c"],
                   3 -> RGBColor["#1d4ed8"], 4 -> RGBColor["#15803d"]},
    Frame -> False, ImageSize -> Small];

palette = {{1, 1, 1}, List @@ RGBColor["#e8a33d"], List @@ RGBColor["#c2410c"],
            List @@ RGBColor["#1d4ed8"], List @@ RGBColor["#15803d"]};

(* Nearest-neighbor upscale by an integer factor: no blur, no anti-aliasing. *)
OrganismImage[outs_List, k_, r_, t_, seed_ : {1}, width_ : 480] := Module[{rows, px},
  rows = CellularAutomaton[{RuleCode[outs, k], k, r}, {seed, 0}, {{0, t}, All}];
  rows = With[{cols = Flatten@Position[Max /@ Transpose[rows], _?Positive]},
    rows[[All, Min[cols] - 1 ;; Max[cols] + 1]]];
  px = Clip[Floor[width/Length[First[rows]]], {1, 12}];
  ImageResize[Image[Map[palette[[# + 1]] &, rows, {2}]],
    px Reverse[Dimensions[rows]], Resampling -> "Nearest"]];

OrganismDataURI[args___] :=
  "data:image/png;base64," <> BaseEncode[ExportByteArray[OrganismImage[args], "PNG"]];

(* Accept a mutation when fitness does not decrease; fitness -Infinity = rejected. *)
AdaptiveRun[k_, r_, steps_, fitness_] := Module[
  {n = k^(2 r + 1), outs, f, cand, fc, case, history = {}},
  outs = ConstantArray[0, n]; f = fitness[outs];
  Do[
    case = RandomInteger[{2, n}];
    cand = ReplacePart[outs, case -> RandomChoice[DeleteCases[Range[0, k - 1], outs[[case]]]]];
    fc = fitness[cand];
    If[fc >= f, outs = cand; If[fc > f, AppendTo[history, {i, fc, outs}]]; f = fc],
    {i, steps}];
  <|"Outcomes" -> outs, "Fitness" -> f, "History" -> history|>];

(* Fitness -|lifetime - target|; History records strict improvements, so the
   first entry with fitness 0 is the step that first hits the target exactly. *)
ExactTargetRun[k_, r_, target_, steps_, cap_ : 200] := Module[{fit, run, hit},
  fit = With[{l = Lifetime[#, k, r, cap]}, If[l === Infinity, -Infinity, -Abs[l - target]]] &;
  run = AdaptiveRun[k, r, steps, fit];
  hit = SelectFirst[run["History"], #[[2]] == 0 &, None];
  <|"target" -> target, "hitStep" -> If[hit === None, Null, hit[[1]]],
    "lifetime" -> Lifetime[run["Outcomes"], k, r, cap], "outcomes" -> run["Outcomes"]|>];

End[];
EndPackage[];
