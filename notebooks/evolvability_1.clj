;; # My evolvability angle on ruliobiology
;;
;; ## Evolving the evolver, part 1: a parametric mutator
;;
;; Stephen Wolfram's minimal model of evolution
;; ([Why Does Biological Evolution Work?](https://writings.stephenwolfram.com/2024/05/why-does-biological-evolution-work-a-minimal-model-for-biological-evolution-and-other-adaptive-processes/), 2024;
;; [Endless Forms Most Beautiful and Most Wonderful](https://writings.stephenwolfram.com/2026/10/endless-forms-most-beautiful-and-most-wonderful-ruliobiology-and-the-theoretical-foundations-of-biological-form/), 2026)
;; evolves the genome, a cellular automaton rule, but keeps the way it mutates
;; fixed: one random case of the rule changes to a random new color. Biology does
;; not keep that fixed. Mutation rates and mutation spectra are themselves
;; heritable and evolve. Mutator alleles spread in bacterial populations by riding
;; along with the improvements they cause, transposons and phages are separate
;; replicators that mutate their hosts, and immune cells target mutation at a few
;; genes. The name for this in biology is the *evolution of evolvability*
;; (what the term means, and the other angles of this series, are in the
;; [series overview](../03-evolvability-0/evolvability_0.html)).
;;
;; This series makes the mutator, M, part of what evolves. Part 1 gives M a simple,
;; fixed shape: a weight per rule case and a rate. Part 2 lets M be a program that
;; rewrites rules, and eventually itself.

^:kindly/hide-code
(ns evolvability-1
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [scicloj.kindly.v4.kind :as kind]
            [wolframite.core :as wl]
            [ruliobiology.evolvability :as ev])
  (:import (javax.imageio ImageIO)))

^:kindly/hide-code
(do (wl/start!)
    (wl/eval (str "Get[\"" (.getAbsolutePath (io/file "wl/Ruliobiology.wl")) "\"]"))
    :ready)

^:kindly/hide-code
(def result (ev/cached "out/evolvability-1.edn"))

^:kindly/hide-code
(def arm-names {:control "fixed uniform Mut" :linked "M inside each genome" :split "M as its own population"})

^:kindly/hide-code
(defn organism-uri [rule steps width]
  (wl/eval (format "OrganismDataURI[{%s}, 5, 1, %d, {1}, %d]"
                   (str/join ", " (vec (ev/table rule))) steps width)))

^:kindly/hide-code
(defn organism-figure [uri caption]
  [:figure {:style {:margin 0}}
   [:img {:src uri :style {:image-rendering "pixelated" :height "420px" :width "auto" :max-width "100%"}}]
   [:figcaption {:style {:font-size "0.85rem" :color "#666" :text-align "center"}} caption]])

^:kindly/hide-code
(defn lineages [arm]
  (for [run (:runs result) :when (= arm (:arm run)) lin (:final run)] lin))

^:kindly/hide-code
(kind/hiccup
 (into [:div {:style {:display "flex" :flex-wrap "wrap" :gap "1.2rem" :align-items "flex-end"}}]
       (for [arm [:control :linked :split]
             :let [lin (apply max-key :fit (lineages arm))]]
         (organism-figure (organism-uri (:rule lin) (inc (:fit lin)) 480)
                          (str (arm-names arm) ": lifetime " (:fit lin))))))

^:kindly/hide-code
(kind/md
 (str "Based on: commit "
      (str/trim (:out (sh/sh "git" "rev-parse" "--short" "HEAD")))
      ", " (str/trim (:out (sh/sh "date" "-Iseconds")))))

;; ## Findings
;;
;; - **An M carried inside the genome collapses.** It drifts until it mutates about
;;   one case, and evolution stalls: median final lifetime 4 against 700 for
;;   Wolfram's fixed Mut. The collapse is drift, not adaptation: with Wolfram's
;;   acceptance rule a failed mutation costs nothing, so nothing holds M in place.
;; - **A separate M population, credited for improvements, does no harm but learns
;;   nothing measurable.** An M that cannot see the organism can only learn what
;;   holds for every organism, and which cases matter differs from rule to rule.
;; - **Next:** an M that reads the organism, in [part 2](../03-evolvability-2/evolvability_2.html).

;; ## The model
;;
;; **Organisms (E).** E is the expressed genome, the genotype of the organism. Mut is the mutation operator, and M the mutation genome that encodes Mut when Mut is itself genetic. Here E is a rule: a symmetric 5-color, nearest-neighbor cellular
;; automaton, the setup of Wolfram's 2026 essay. Mirror-image neighborhoods share
;; an outcome and the all-white neighborhood stays white, which leaves 74 free
;; cases. The pattern grows from one cell. Fitness is lifetime, the number of
;; steps until the pattern dies out. Patterns that never die, or outlive the
;; 2000-step cap, get 0. An attempt is Wolfram's: mutate, and keep the mutant if
;; lifetime does not drop. Every lineage starts from the null rule.
;;
;; **Mutators (Mut and M).** An M is a weight for each of the 74 cases plus a rate λ. One
;; mutation changes 1 + Poisson(λ) distinct cases, drawn by weight, each to a
;; random different color. The fixed uniform Mut (equal weights, λ = 0) is Wolfram's
;; point mutation; it has no M. An M changes itself by multiplying every weight and λ by
;; log-normal noise (σ = 0.3), the self-adaptation used in [evolution strategies](https://en.wikipedia.org/wiki/Evolution_strategy).
;;
;; **Three arms**, each 8 replicates of 32 independent E lineages and 1500
;; attempts per lineage:
;;
;; | Arm | Mutator | How M is selected |
;; |---|---|---|
;; | Control | fixed uniform Mut, no M | not at all |
;; | Linked | each genome carries its own M, mutated before it is applied | only by being kept or thrown away with the rule mutation it produced |
;; | Split | a separate population of 16 M's; each attempt pairs a random M with an E | M is credited with each improvement it produces; every 25 rounds the worst quarter of M's is replaced by mutated copies of the best quarter |
;;
;; Why the split arm: with Wolfram's acceptance rule, a failed attempt costs a
;; lineage nothing. In the linked arm an M that mostly hits cases with no effect is
;; never punished, and it gets kept every time, because a mutation without effect
;; never lowers lifetime. The prediction is that linked M's drift toward such
;; neutral cases. The split arm makes failure cost something: an M that produces
;; no improvements loses its place.
;;
;; The simulator is plain Clojure
;; ([`evolvability.clj`](https://github.com/benjamin-asdf/ruliobiology/blob/main/src/ruliobiology/evolvability.clj)), seeded and
;; reproducible. Its lifetimes match `Lifetime` in the Wolfram package on 200 test
;; rules, including evolved ones up to lifetime 964
;; ([`check_lifetime.clj`](https://github.com/benjamin-asdf/ruliobiology/blob/main/src/ruliobiology/check_lifetime.clj)).

(:config result)

;; ## Helpers

(defn quantile [xs q]
  (when (seq xs)
    (let [v (vec (sort xs))] (nth v (min (dec (count v)) (int (* q (count v))))))))

(defn median [xs] (quantile xs 0.5))

(defn wl-image
  "Renders a Wolfram expression (string) to PNG and returns the image."
  [expr]
  (let [f (java.io.File/createTempFile "wl-img" ".png")]
    (wl/eval (format "Export[\"%s\", %s, ImageResolution -> 144]" (.getAbsolutePath f) expr))
    (ImageIO/read f)))

(defn wl-list [xs] (str "{" (str/join ", " xs) "}"))

(def arms [:control :linked :split])

(def colors {:control "Gray" :linked "RGBColor[\"#c2410c\"]" :split "RGBColor[\"#1d4ed8\"]"})

(defn snapshots
  "Snapshots of one arm, pooled over replicates: attempt -> vector of snapshots."
  [arm]
  (group-by :attempt (for [run (:runs result) :when (= arm (:arm run)) s (:trajectory run)] s)))

(defn line-plot
  "One line per arm; series maps arm -> [[x y] ...]."
  [series y-label & [opts]]
  (wl-image
   (format "ListLinePlot[%s, PlotStyle -> %s, Frame -> True, FrameLabel -> {\"mutation attempts\", \"%s\"}, PlotLegends -> %s, ImageSize -> 520 %s]"
           (wl-list (for [a arms] (wl-list (for [[x y] (series a)] (wl-list [x y])))))
           (wl-list (map colors arms))
           y-label
           (wl-list (map #(str "\"" (arm-names %) "\"") arms))
           (or opts ""))))

;; ## 1. How fast does lifetime grow?
;;
;; Median lifetime over all 256 lineages of an arm, with the quartiles in the
;; table below.

(def lifetime-series
  (into {} (for [a arms]
             [a (for [[t ss] (sort-by key (snapshots a))]
                  [t (double (median (mapcat :fits ss)))])])))

(line-plot lifetime-series "median lifetime")

(kind/table
 (for [a arms :let [fits (map :fit (lineages a))]]
   {:arm (arm-names a)
    :q25 (quantile fits 0.25) :median (median fits) :q75 (quantile fits 0.75)
    :max (apply max fits)}))

;; The ceiling-proof measure is the number of attempts a lineage needs to first
;; reach a lifetime: Chaitin's question of how fast evolution climbs, read on this
;; model. "Reached" counts the lineages that got there within 1500 attempts.

(def first-hit-table
  (for [a arms t ev/thresholds
        :let [lins (lineages a)
              hits (keep #(get-in % [:first-hit t]) lins)]]
    {:arm (arm-names a) :lifetime t
     :reached (format "%d of %d" (count hits) (count lins))
     :median-attempts (median hits)}))

(kind/table first-hit-table)

;; Lineages in the split arm share their M population, so they are not
;; independent within a replicate. Per replicate, the fraction of lineages that
;; reach lifetime 100:

(kind/table
 {:column-names (into ["arm"] (map #(str "replicate " %) (range 1 9)))
  :row-vectors (for [a arms]
                 (into [(arm-names a)]
                       (for [run (filter #(= a (:arm %)) (:runs result))]
                         (format "%.2f" (/ (double (count (keep #(get-in % [:first-hit 100]) (:final run))))
                                           (count (:final run)))))))})

;; ## 2. Stuck at birth
;;
;; Some lineages never leave lifetime 1, the null rule's lifetime. At the start only
;; two cases fire, (0,1,0) and the mirror pair (0,0,1)/(1,0,0), so mutations to all
;; other cases are neutral and always kept. They fill the unused part of the rule
;; with random colors. Once that has happened, the first mutation that makes the
;; seed grow sends the pattern into that random rule, which almost always grows
;; forever and scores 0. The longer a lineage waits, the more of the rule is
;; random and the harder it is to escape.

(kind/table
 (for [a arms :let [fits (map :fit (lineages a))]]
   {:arm (arm-names a)
    :still-at-1 (count (filter #(<= (long %) 1) fits))
    :of (count fits)}))

;; ## 3. Where does M put its weight?
;;
;; At every 250th attempt, each case of each lineage's current rule is put in one
;; of three classes:
;;
;; - **unused**: never fires during development, so mutating it changes nothing;
;; - **late**: fires, but only after the first 30 steps;
;; - **early**: fires within the first 30 steps, the part of development that
;;   Wolfram finds conserved across an evolutionary history.
;;
;; Enrichment is M's total weight on a class divided by the share of cases in that
;; class. The uniform Mut has enrichment 1 everywhere. In the split arm every E is
;; paired with every M equally often, so its enrichment averages over all (M, E)
;; pairs.

(defn class-mass
  "Weight of probability vector w on each class, given a classes string."
  [w classes]
  (reduce (fn [acc [p c]] (update acc c + p)) {\0 0.0 \1 0.0 \2 0.0} (map vector w classes)))

(defn class-share [classes]
  (let [n (double (count classes))]
    (into {\0 0.0 \1 0.0 \2 0.0} (map (fn [[c xs]] [c (/ (count xs) n)]) (group-by identity classes)))))

(defn enrichment
  "Mean mass and mean share of each class over (M, E) pairs of one snapshot."
  [arm {:keys [ms classes]}]
  (let [pairs (case arm
                :control (for [c classes] [(vec (repeat ev/n-free (/ 1.0 ev/n-free))) c])
                :linked (map vector ms classes)
                :split (for [m ms c classes] [m c]))
        mean (fn [f k] (/ (reduce + (map #(get (f %) k) pairs)) (count pairs)))]
    (into {} (for [k [\0 \1 \2]]
               [k {:mass (mean (fn [[w c]] (class-mass w c)) k)
                   :share (mean (fn [[_ c]] (class-share c)) k)}]))))

(def class-names {\0 "unused" \1 "late" \2 "early"})

(def enrichment-series
  "arm -> attempt -> class -> mass/share, pooled over replicates."
  (into {}
        (for [a arms]
          [a (into (sorted-map)
                   (for [[t ss] (snapshots a)
                         :let [es (keep #(when (:classes %) (enrichment a %)) ss)]
                         :when (seq es)]
                     [t (into {} (for [k [\0 \1 \2]]
                                   [k (let [mass (/ (reduce + (map #(get-in % [k :mass]) es)) (count es))
                                            share (/ (reduce + (map #(get-in % [k :share]) es)) (count es))]
                                        {:mass mass :share share
                                         :enrichment (if (pos? share) (/ mass share) Double/NaN)})]))]))])))

(kind/table
 (for [a arms
       :let [[t e] (last (enrichment-series a))]
       k [\0 \1 \2]]
   {:arm (arm-names a) :attempt t :class (class-names k)
    :share-of-cases (format "%.2f" (get-in e [k :share]))
    :M-weight (format "%.2f" (get-in e [k :mass]))
    :enrichment (format "%.2f" (get-in e [k :enrichment]))}))

;; Enrichment of unused cases over time (above 1: M prefers cases whose mutation
;; changes nothing):

(line-plot (into {} (for [a arms] [a (for [[t e] (enrichment-series a)] [t (get-in e [\0 :enrichment])])]))
           "enrichment of unused cases")

;; Enrichment of early cases over time (below 1: M avoids the conserved early
;; development):

(line-plot (into {} (for [a arms] [a (for [[t e] (enrichment-series a)] [t (get-in e [\2 :enrichment])])]))
           "enrichment of early cases")

;; ## 4. How many cases does a mutation change?
;;
;; Median rate λ (the mean number of extra cases changed per mutation). The control
;; is fixed at 0.

(line-plot (into {} (for [a arms]
                      [a (for [[t ss] (sort-by key (snapshots a))]
                           [t (double (median (mapcat :lams ss)))])]))
           "median λ")

;; ## 5. How concentrated is M?
;;
;; Effective number of cases, exp(entropy of M's weights): 74 for the uniform Mut,
;; 1 for an M that only ever mutates one case.

(defn effective-cases [w]
  (Math/exp (- (reduce + (map #(if (pos? (double %)) (* (double %) (Math/log %)) 0.0) w)))))

(line-plot (into {} (for [a arms]
                      [a (for [[t ss] (sort-by key (snapshots a))]
                           [t (if (= a :control) 74.0 (double (median (map effective-cases (mapcat :ms ss)))))])]))
           "effective number of cases")

;; ## What it shows
;;
;; - **An M that rides inside the genome collapses.** Linked M's start uniform and
;;   end up mutating about one case: their effective number of cases falls from 74
;;   to 7 by attempt 100 and to 1.25 by attempt 1500. Lineages that mutate one case
;;   over and over stop climbing: median final lifetime 4 against 700 for the
;;   control, 74 of 256 lineages still at lifetime 1 (control: 30), and 1 of 256
;;   reaching lifetime 1000 (control: 102).
;; - **The collapse is drift, not adaptation.** A neutral mutation is always kept,
;;   and the M that produced it is kept with it, so M takes an unselected random
;;   walk in log-weight space. A random walk in log weights concentrates the
;;   weight on whichever case happens to be ahead. Selection on M is too weak to
;;   stop it. The one direction selection does push is weak and the one
;;   predicted: linked M's put less weight on early cases (enrichment 0.70) and
;;   slightly more on unused ones (1.09). Their rate λ also shrinks, from 0.05 to
;;   a median of 0.002, because multi-case mutations are more often harmful and
;;   get rejected. That is selection for robustness, not for evolvability.
;; - **An M population with credit does no harm, but learns nothing measurable
;;   either.** Split M's keep their spread (57 effective cases at the end), their
;;   enrichment is 1.00 for every class, and their λ stays where it started. Split
;;   lineages escape lifetime 1 a little more often (20 stuck against 30) and
;;   reach lifetime 100 a little more often (218 against 201 of 256), but the
;;   per-replicate fractions overlap with the control's, and the time to reach
;;   lifetime 1000 is no shorter (median 634 against 594 attempts).
;; - **Why the split M can't learn much here.** A parametric M doesn't see the
;;   organism, so it can only learn what holds for every organism. But which cases
;;   are unused, late or early differs from rule to rule. And improvements are
;;   rare, so the credit an M collects over 25 rounds is mostly noise.
;; - **In biological terms,** a mutator carried in the genome with no cost for
;;   failed mutations behaves like Lynch's drift-barrier picture taken to the
;;   extreme: nothing holds the mutation machinery in place, so it degenerates.
;;   Mutator alleles succeed in real bacteria because clones compete, which is the
;;   ingredient this linked arm lacks. In the experiment of Barnett, Meister and
;;   Rainey (2025), bacteria evolved localized hypermutation, and central to this
;;   was selection between lineages: a lineage succeeded by being able to evolve back and forth
;;   between two phenotypes ([PubMed](https://pubmed.ncbi.nlm.nih.gov/39977489/)).

;; ## Loose threads
;;
;; - **Self-adaptation step size.** The collapse speed depends on σ = 0.3; a sweep
;;   over σ would show whether any setting keeps a linked M useful.
;; - **Linked M with competing clones.** Give the linked arm a tournament among
;;   lineages, the mutator-allele setting from bacteria, to separate "M is linked"
;;   from "nothing selects M".
;; - **An M that sees the organism.** This is part 2: M as a short program over
;;   the rule (copy a case, permute colors, mutate where a case fires late), so it
;;   can target what matters for each rule instead of learning one average.
;; - **Stuck at birth.** About one in eight control lineages never leaves lifetime 1.
;;   How fast neutral drift closes that exit is a measurable question of its own.
