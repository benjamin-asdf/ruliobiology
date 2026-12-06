#!/usr/bin/env wolframscript
(* Builds post.nb (evaluated) and post.html from cached sweep results in out/.
   Run scripts/lifetime_gaps.wls first (final run, about 2 min). Usage: build.wls "<based-on line>" *)

root = FileNameJoin[{DirectoryName[$InputFileName], "..", ".."}];
here = DirectoryName[$InputFileName];
basedOn = If[Length[$ScriptCommandLine] > 1, $ScriptCommandLine[[2]], "uncommitted"];

text[s_] := Cell[s, "Text"];
code[s_] := Cell[BoxData[s], "Input"];

cells = {
  Cell["Gaps in the lifetime spectrum", "Title"],
  Cell["Re-cooking a loose thread from Stephen Wolfram's \"Why Does Biological Evolution Work?\" (2024)", "Subtitle"],
  text["Based on: " <> basedOn],

  Cell["The model", "Section"],
  text["A genotype is a 1D cellular automaton rule. The phenotype is the pattern it grows from a seed. Fitness is lifetime: the number of steps until the pattern dies out. Patterns that never die count as unfit. Here: 2 colors, radius 2, left-right symmetric rules with the all-white neighborhood fixed to white, which leaves 19 free bits, 524,288 rules."],
  code["SetDirectory[\"" <> root <> "\"];\nGet[\"wl/Ruliobiology.wl\"];\nlifes = Import[\"out/sym-k2r2-seed-1.wxf\"];\nfin = Select[lifes, # < Infinity &];\n{Length[lifes], Length[fin], Max[fin]}"],
  text["Wolfram reports 77,624 finite-lifetime rules and a maximum lifetime of 65. The exhaustive sweep reproduces both numbers exactly."],

  Cell["The longest-lived organism", "Section"],
  code["best = SymmetricOutcomes[IntegerDigits[First@FirstPosition[lifes, 65] - 1, 2, 19], 2, 2];\nPatternPlot[best, 2, 2, 66]"],

  Cell["The spectrum has holes", "Section"],
  text["In the full 2-color radius-2 space Wolfram found a rule with lifetime 308 but none with lifetime 300, and guessed that richer initial conditions would close such gaps. The symmetric space already shows the effect: which lifetimes up to the maximum are never realized?"],
  code["missing1 = Complement[Range[Max[fin]], Union[fin]]"],
  code["ListLogLogPlot[Tally[fin], PlotRange -> All, Frame -> True,\n FrameLabel -> {\"lifetime\", \"number of rules\"}, ImageSize -> Medium]"],
  text["Above lifetime 24 most values are missing: the long-lived rules are rare isolated points on a power-law tail, not a continuum."],

  Cell["Do richer seeds fill the holes?", "Section"],
  text["Same sweep, but grown from two adjacent black cells (cap 120 steps)."],
  code["lifes2 = Import[\"out/sym-k2r2-seed-11.wxf\"];\nfin2 = Select[lifes2, # < Infinity &];\nmissing2 = Complement[Range[Max[fin2]], Union[fin2]];\n{Length[fin2], Max[fin2], missing2}"],
  code["Complement[Range[65], Union[fin, fin2]]"],
  text["No. The two-cell seed has a shorter maximum (39) and its own holes, and the union of both seeds still misses most lifetimes from 27 to 64. In this small space, \"use a different seed\" does not close the gaps; it gives a different sparse spectrum."],

  Cell["Loose threads left", "Section"],
  text["Is the hole pattern a property of the rule space (lifetime is a sum of a few quasi-independent \"mechanism\" durations) or of the seed? A cheap next test: decompose each long-lived pattern into its interacting structures and check whether lifetimes add."]
};

UsingFrontEnd[
  nb = NotebookPut[Notebook[cells, StyleDefinitions -> "Default.nb"]];
  NotebookEvaluate[nb, InsertResults -> True];
  NotebookSave[nb, FileNameJoin[{here, "post.nb"}]];
  Export[FileNameJoin[{here, "post.html"}], nb, "HTML"];
  NotebookClose[nb]];
Print["wrote post.nb and post.html"];
