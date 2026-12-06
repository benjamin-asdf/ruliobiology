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

(* Evaluate input cells in this kernel, insert output cells, write post.nb with Put
   (no front-end notebook evaluation: it hangs headless) and post.html with PNGs. *)
n = 0;
evalCell[Cell[BoxData[src_String], "Input"]] := Module[{res = ToExpression[src], out},
  out = If[Head[res] === Graphics || Head[res] === Graphics3D,
    n++; Export[FileNameJoin[{here, "fig-" <> ToString[n] <> ".png"}], res, ImageResolution -> 144];
    <|"png" -> "fig-" <> ToString[n] <> ".png"|>,
    <|"text" -> ToString[Short[res, 6], InputForm]|>];
  {Cell[BoxData[src], "Input"], Cell[BoxData[ToBoxes[res]], "Output"], <|"src" -> src|> ~Join~ out}];
evalCell[c_] := {c, Nothing, c};

evaluated = evalCell /@ cells;
Put[Notebook[Flatten[evaluated[[All, 1 ;; 2]]]], FileNameJoin[{here, "post.nb"}]];

esc[s_] := StringReplace[s, {"&" -> "&amp;", "<" -> "&lt;", ">" -> "&gt;"}];
html[Cell[s_String, "Title"]] := "<h1>" <> esc[s] <> "</h1>";
html[Cell[s_String, "Subtitle"]] := "<p class=sub>" <> esc[s] <> "</p>";
html[Cell[s_String, "Section"]] := "<h2>" <> esc[s] <> "</h2>";
html[Cell[s_String, "Text"]] := "<p>" <> esc[s] <> "</p>";
html[a_Association] := "<pre class=in>" <> esc[a["src"]] <> "</pre>" <>
  If[KeyExistsQ[a, "png"], "<img src=\"" <> a["png"] <> "\">", "<pre class=out>" <> esc[a["text"]] <> "</pre>"];
page = "<!doctype html><meta charset=utf-8><meta name=viewport content='width=device-width'>" <>
  "<title>Gaps in the lifetime spectrum</title><style>:root{color-scheme:light}" <>
  "body{font:17px/1.55 Georgia,serif;max-width:46rem;margin:3rem auto;padding:0 1rem;color:#222;background:#fff}" <>
  "h1{font-size:2rem;margin-bottom:.2rem}.sub{color:#666;margin-top:0}h2{margin-top:2.2rem}" <>
  "pre{font:13px/1.45 ui-monospace,monospace;padding:.7rem .9rem;overflow-x:auto;white-space:pre-wrap}" <>
  ".in{background:#f4f1ea;border-left:3px solid #c2410c}.out{background:#fafafa;border-left:3px solid #bbb}" <>
  "img{max-width:100%;display:block;margin:.6rem 0}</style>" <>
  StringRiffle[html /@ evaluated[[All, 3]], "\n"];
Export[FileNameJoin[{here, "post.html"}], page, "Text"];
Print["wrote post.nb, post.html, ", n, " figures"];
