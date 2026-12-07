#!/usr/bin/env wolframscript
(* Builds post.nb (evaluated) and post.html from cached sweep results in out/.
   Run scripts/lifetime_gaps.wls first (final run, about 2 min). Usage: build.wls "<based-on line>" *)

root = FileNameJoin[{DirectoryName[$InputFileName], "..", ".."}];
here = DirectoryName[$InputFileName];
basedOn = If[Length[$ScriptCommandLine] > 1, $ScriptCommandLine[[2]], "uncommitted"];

Get[FileNameJoin[{root, "wl", "Ruliobiology.wl"}]];
heroLifes = Import[FileNameJoin[{root, "out", "sym-k2r2-seed-1.wxf"}]];
(* The five longest lifetimes, one organism each. *)
hero = Table[{l, SymmetricOutcomes[IntegerDigits[First@FirstPosition[heroLifes, l] - 1, 2, 19], 2, 2]},
  {l, Take[Reverse@Union@Select[heroLifes, # < Infinity &], 5]}];
Do[Export[FileNameJoin[{here, "hero-" <> ToString[h[[1]]] <> ".png"}], OrganismImage[h[[2]], 2, 2, h[[1]] + 1, {1}, 240]], {h, hero}];

text[s_] := Cell[s, "Text"];
code[s_] := Cell[BoxData[s], "Input"];

cells = {
  Cell["Gaps in the lifetime spectrum", "Title"],
  Cell["Re-cooking a loose thread from Stephen Wolfram's \"Why Does Biological Evolution Work?\" (2024)", "Subtitle"],
  Cell["Gallery", "Gallery"],
  text["Based on: " <> basedOn],

  Cell["Findings", "Section"],
  text["The symmetric 2-color radius-2 space reproduces Wolfram's numbers exactly: 77,624 finite-lifetime rules, maximum lifetime 65."],
  text["The lifetime spectrum has holes: above lifetime 24 most values are never realized. The long-lived rules are rare isolated points on a power-law tail, not a continuum."],
  text["Richer seeds do not fill them: grown from two cells, the space has its own holes, and both seeds together still miss 35 of the 41 lifetimes from 25 to 65."],

  Cell["The model", "Section"],
  text["A genotype is a 1D cellular automaton rule. The phenotype is the pattern it grows from a seed. Fitness is lifetime: the number of steps until the pattern dies out. Patterns that never die count as unfit. Here: 2 colors, radius 2, left-right symmetric rules with the all-white neighborhood fixed to white, which leaves 19 free bits, 524,288 rules."],
  code["SetDirectory[\"" <> root <> "\"];\nGet[\"wl/Ruliobiology.wl\"];\nlifes = Import[\"out/sym-k2r2-seed-1.wxf\"];\nfin = Select[lifes, # < Infinity &];\n{Length[lifes], Length[fin], Max[fin]}"],
  text["Wolfram reports 77,624 finite-lifetime rules and a maximum lifetime of 65. The exhaustive sweep reproduces both numbers exactly."],

  Cell["The longest-lived organism", "Section"],
  code["best = SymmetricOutcomes[IntegerDigits[First@FirstPosition[lifes, 65] - 1, 2, 19], 2, 2];\nOrganismImage[best, 2, 2, 66]"],

  Cell["The spectrum has holes", "Section"],
  text["In the full 2-color radius-2 space Wolfram found a rule with lifetime 308 but none with lifetime 300, and guessed that richer initial conditions would close such gaps. The symmetric space already shows the effect: which lifetimes up to the maximum are never realized?"],
  code["missing1 = Complement[Range[Max[fin]], Union[fin]]"],
  code["ListLogLogPlot[Tally[fin], PlotRange -> All, Frame -> True,\n FrameLabel -> {\"lifetime\", \"number of rules\"}, ImageSize -> Medium]"],
  text["Above lifetime 24 most values are missing: the long-lived rules are rare isolated points on a power-law tail, not a continuum."],

  Cell["Do richer seeds fill the holes?", "Section"],
  text["Same sweep, but grown from two adjacent black cells (cap 120 steps)."],
  code["lifes2 = Import[\"out/sym-k2r2-seed-11.wxf\"];\nfin2 = Select[lifes2, # < Infinity &];\nmissing2 = Complement[Range[Max[fin2]], Union[fin2]];\n{Length[fin2], Max[fin2], missing2}"],
  code["Complement[Range[65], Union[fin, fin2]]"],
  text["No. The two-cell seed has a shorter maximum (39) and its own holes, and the union of both seeds still misses 35 of the 41 lifetimes from 25 to 65. In this small space, \"use a different seed\" does not close the gaps; it gives a different sparse spectrum."],

  Cell["Loose threads left", "Section"],
  text["Is the hole pattern a property of the rule space (lifetime is a sum of a few quasi-independent \"mechanism\" durations) or of the seed? A cheap next test: decompose each long-lived pattern into its interacting structures and check whether lifetimes add."]
};

(* Evaluate input cells in this kernel, insert output cells, write post.nb with Put
   (no front-end notebook evaluation: it hangs headless) and post.html with PNGs. *)
n = 0;
evalCell[Cell[BoxData[src_String], "Input"]] := Module[{res = ToExpression[src], out},
  out = If[MatchQ[Head[res], Graphics | Graphics3D | Image],
    n++; Export[FileNameJoin[{here, "fig-" <> ToString[n] <> ".png"}], res,
      Sequence @@ If[Head[res] === Image, {}, {ImageResolution -> 144}]];
    <|"png" -> "fig-" <> ToString[n] <> ".png"|>,
    <|"text" -> ToString[res, InputForm]|>];
  {Cell[BoxData[src], "Input"], Cell[BoxData[ToBoxes[res]], "Output"], <|"src" -> src|> ~Join~ out}];
evalCell[Cell["Gallery", "Gallery"]] := {
  Cell[BoxData[ToBoxes[Row[Labeled[OrganismImage[#[[2]], 2, 2, #[[1]] + 1, {1}, 240], "lifetime " <> ToString[#[[1]]]] & /@ hero, "  "]]], "Output"],
  {}, <|"gallery" -> hero[[All, 1]]|>};
evalCell[c_] := {c, {}, c};

evaluated = evalCell /@ cells;
Put[Notebook[Flatten[evaluated[[All, 1 ;; 2]]]], FileNameJoin[{here, "post.nb"}]];

esc[s_] := StringReplace[s, {"&" -> "&amp;", "<" -> "&lt;", ">" -> "&gt;"}];
html[Cell[s_String, "Title"]] := "<h1>" <> esc[s] <> "</h1>";
html[Cell[s_String, "Subtitle"]] := "<p class=sub>" <> esc[s] <> "</p>";
html[Cell[s_String, "Section"]] := "<h2>" <> esc[s] <> "</h2>";
html[Cell[s_String, "Text"]] := "<p>" <> esc[s] <> "</p>";
html[a_Association /; KeyExistsQ[a, "gallery"]] := "<div class=gallery>" <>
  StringJoin[("<figure><img src=\"hero-" <> ToString[#] <> ".png\"><figcaption>lifetime " <> ToString[#] <> "</figcaption></figure>") & /@ a["gallery"]] <> "</div>";
html[a_Association] := "<pre class=in>" <> esc[a["src"]] <> "</pre>" <>
  If[KeyExistsQ[a, "png"], "<img src=\"" <> a["png"] <> "\">", "<pre class=out>" <> esc[a["text"]] <> "</pre>"];
page = "<!doctype html><meta charset=utf-8><meta name=viewport content='width=device-width'>" <>
  "<title>Gaps in the lifetime spectrum</title><style>:root{color-scheme:light}" <>
  "body{font:17px/1.55 Georgia,serif;max-width:46rem;margin:3rem auto;padding:0 1rem;color:#222;background:#fff}" <>
  "h1{font-size:2rem;margin-bottom:.2rem}.sub{color:#666;margin-top:0}h2{margin-top:2.2rem}" <>
  "pre{font:13px/1.45 ui-monospace,monospace;padding:.7rem .9rem;overflow-x:auto;white-space:pre-wrap}" <>
  ".in{background:#f4f1ea;border-left:3px solid #c2410c}.out{background:#fafafa;border-left:3px solid #bbb}" <>
  "img{max-width:100%;display:block;margin:.6rem 0;image-rendering:pixelated}" <>
  ".gallery{display:flex;flex-wrap:wrap;gap:1.2rem;align-items:flex-end;margin:1.5rem 0}" <>
  ".gallery figure{margin:0}.gallery img{max-height:170px;width:auto}" <>
  "figcaption{font-size:.85rem;color:#666;text-align:center}</style>" <>
  StringRiffle[html /@ evaluated[[All, 3]], "\n"];
Export[FileNameJoin[{here, "post.html"}], page, "Text"];
Print["wrote post.nb, post.html, ", n, " figures"];
