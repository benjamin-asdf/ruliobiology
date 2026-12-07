;; # Evolving an exact lifetime
;;
;; Re-cooking a loose thread from Stephen Wolfram's
;; [Why Does Biological Evolution Work?](https://writings.stephenwolfram.com/2024/05/why-does-biological-evolution-work-a-minimal-model-for-biological-evolution-and-other-adaptive-processes/) (2024).
;; His minimal model maximizes lifetime. He mentions that one could instead ask
;; for an *exact* lifetime, such as 50, and leaves it there. This notebook asks it.
;;
;; Clojure drives the Wolfram Engine through [Wolframite](https://github.com/scicloj/wolframite);
;; [Clay](https://github.com/scicloj/clay) renders this namespace.

^:kindly/hide-code
(ns exact-lifetime
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [scicloj.kindly.v4.kind :as kind]
            [wolframite.core :as wl]
            [ruliobiology.exact-lifetime :as ex])
  (:import (javax.imageio ImageIO)))

^:kindly/hide-code
(defn organism-uri
  "Crisp PNG data URI of the pattern grown by a 3-color rule."
  [outcomes steps width]
  (wl/eval (format "OrganismDataURI[{%s}, 3, 1, %d, {1}, %d]"
                   (str/join ", " outcomes) steps width)))

^:kindly/hide-code
(defn organism-figure [uri caption]
  [:figure {:style {:margin 0}}
   [:img {:src uri :style {:image-rendering "pixelated" :height "230px" :width "auto"}}]
   [:figcaption {:style {:font-size "0.85rem" :color "#666" :text-align "center"}} caption]])

^:kindly/hide-code
(kind/hiccup
 (do (ex/kernel! 0)
     (into [:div {:style {:display "flex" :flex-wrap "wrap" :gap "1.2rem" :align-items "flex-end"}}]
           (for [[target rs] (sort-by key (group-by :target (:runs (ex/cached "out/exact-lifetime.edn"))))
                 :let [hit (first (filter :hit-step rs))]
                 :when hit]
             (organism-figure (organism-uri (:outcomes hit) (inc target) 220)
                              (str "lifetime exactly " target ", hit at step " (:hit-step hit))))))
 )

^:kindly/hide-code
(kind/md
 (str "Based on: commit "
      (str/trim (:out (sh/sh "git" "rev-parse" "--short" "HEAD")))
      ", " (str/trim (:out (sh/sh "date" "-Iseconds")))))

;; ## Findings
;;
;; - **Exact targets get hard fast.** Out of 32 runs of 3000 mutations each, 31
;;   hit lifetime 10 exactly, 19 hit 20, 5 hit 30, 1 hit 50, and none hit 75 or 100.
;; - **The misses are traps, not slowness.** For every run that missed 50, no single
;;   mutation gets closer, and most final rules have no neutral mutation either.
;;   The neutral set Wolfram's evolution drifts through is a single rule here.
;; - **This fits the sparse lifetime spectrum** of the companion post: when most
;;   long lifetimes are holes, an exact long target usually sits in one.

;; ## The model
;;
;; A genotype is a 3-color, nearest-neighbor cellular automaton rule: 27 cases,
;; the all-white case fixed to white. The phenotype is the pattern grown from one
;; cell. Fitness is $-|\text{lifetime} - T|$ for a target lifetime $T$; patterns
;; that never die (or outlive a 200-step cap) are rejected. Starting from the null
;; rule, each step makes one random point mutation and keeps it if fitness does
;; not drop. The whole loop is `ExactTargetRun` in the shared Wolfram package.

(ex/kernel! 0)

;; ## The experiment
;;
;; Six targets, 32 runs each, 3000 mutation steps per run. Results come from the
;; cached final run (`clojure -M:dev -m ruliobiology.exact-lifetime final`).

(def result (ex/cached "out/exact-lifetime.edn"))

(:config result)

(defn median [xs]
  (when (seq xs) (nth (sort xs) (quot (count xs) 2))))

(def summary
  (for [[target rs] (sort-by key (group-by :target (:runs result)))
        :let [hits (keep :hit-step rs)]]
    {:target target
     :runs (count rs)
     :hit (count hits)
     :hit-rate (format "%.0f%%" (* 100.0 (/ (count hits) (count rs))))
     :median-steps-to-hit (median hits)
     :median-final-error (median (map #(Math/abs (- (:lifetime %) target))
                                      (remove (comp keyword? :lifetime) rs)))}))

(kind/table summary)

(defn wl-image
  "Renders a Wolfram expression (string) to PNG and returns the image."
  [expr]
  (let [f (java.io.File/createTempFile "wl-img" ".png")]
    (wl/eval (format "Export[\"%s\", %s, ImageResolution -> 144]" (.getAbsolutePath f) expr))
    (ImageIO/read f)))

;; Final lifetimes per target (one point per run; the dashed line is the target):

(wl-image
 (format "ListPlot[%s, Frame -> True, FrameLabel -> {\"target lifetime\", \"final lifetime\"}, PlotRange -> {{0, 110}, {0, 110}}, Epilog -> {Dashed, Gray, Line[{{0, 0}, {110, 110}}]}, ImageSize -> 420]"
         (str "{" (str/join ", " (for [r (:runs result) :when (number? (:lifetime r))]
                                   (str "{" (:target r) ", " (:lifetime r) "}"))) "}")))

;; ## An organism that hit 50 exactly

(def hit-50 (first (filter #(and (= 50 (:target %)) (:hit-step %)) (:runs result))))

(select-keys hit-50 [:hit-step :lifetime])

;; Wolframite takes Wolfram code as Clojure data. Re-checking that lifetime
;; with a fresh call, written as a Clojure list:

(wl/eval (list 'Lifetime (:outcomes hit-50) 3 1))

(when hit-50
  (kind/hiccup (organism-figure (organism-uri (:outcomes hit-50) 51 480) "lifetime 50")))

;; ## Stuck, or just slow?
;;
;; For every run that missed its target of 50, look at all 52 single point
;; mutants of its final rule: how many get strictly closer to 50, and how many
;; are neutral (equally close)?

(def neighbor-check
  (for [r (:runs result)
        :when (and (= 50 (:target r)) (nil? (:hit-step r)) (number? (:lifetime r)))]
    (let [[better neutral]
          (wl/eval (format "With[{o = {%s}, f = With[{l = Lifetime[#, 3, 1, 200]}, If[l === Infinity, -Infinity, -Abs[l - 50]]] &},
                     With[{f0 = f[o], ms = Flatten[Table[ReplacePart[o, c -> v], {c, 2, 27}, {v, DeleteCases[{0, 1, 2}, o[[c]]]}], 1]},
                       {Count[f /@ ms, x_ /; x > f0], Count[f /@ ms, x_ /; x == f0]}]]"
                           (str/join ", " (:outcomes r))))]
      {:lifetime (:lifetime r) :better-mutants better :neutral-mutants neutral})))

(kind/table neighbor-check)

;; ## What it shows
;;
;; - **Exact targets get hard fast.** 31 of 32 runs hit lifetime 10 exactly, 19 hit 20,
;;   5 hit 30, 1 hit 50, and none hit 75 or 100 within 3000 mutations.
;; - **Far from the target, "exact" is just "longer".** Runs aiming at 75 or 100
;;   end at lifetimes much like the runs aiming at 50, mostly 20 to 60: below the
;;   target the fitness is plain lifetime maximization, and that climb stalls in the
;;   same places.
;; - **The misses are traps, not slowness.** For every run that missed 50, no single
;;   mutation gets closer, and most final rules have no neutral mutation either, so
;;   there is no neutral network to drift along. Wolfram's picture of evolution
;;   "rattling around" in fitness-neutral sets until it finds a way up breaks down
;;   here: the neutral set is a single rule.
;; - **Overshoot is allowed.** A few runs aimed at 50 ended at 61, 64 or 75: a jump
;;   past the target is accepted when it lands closer than where the run was.
;; - This fits the sparse lifetime spectrum from the companion Mathematica post:
;;   when most long lifetimes are holes, an exact long target usually sits in one.

;; ## Loose threads left
;;
;; - Is the trap one mutation deep? Check all ~1,350 double mutants of each stuck rule.
;; - Accept slightly worse mutations (annealing) instead of Wolfram's strict rule, and
;;   compare hit rates at the same number of steps.
;; - Reproducibility: `SeedRandom` seeds only the main kernel, not the parallel
;;   subkernels, so the final run is not bit-for-bit repeatable yet.
