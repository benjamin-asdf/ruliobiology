;; # My evolvability angle on ruliobiology
;;
;; ## Evolving the evolver, part 2: a mutation language
;;
;; In Wolfram's minimal model of evolution, the organism (a cellular automaton
;; rule) evolves, but the way it varies is fixed: one random point mutation at a
;; time. *Evolving the evolver* makes that mutation process itself heritable and
;; open to selection, so evolution can also improve how it searches. This is
;; meta-evolution: selection acts not only on what an organism is, but on how it
;; produces variants. The question is whether a lineage can learn to make
;; mutations that more often lead somewhere, that is, whether evolvability can
;; itself evolve. Three names run through the series: **E** is the organism's rule
;; (the expressed genome), **Mut** is the mutation operator, and **M** is the
;; genome that encodes Mut when Mut is itself evolving.
;;
;; [Part 1](../03-evolvability-1/evolvability_1.html) gave the mutator a fixed
;; shape: a weight per rule case and a rate. That M could not see the organism, so
;; it could only learn what holds for every organism, and it learned nothing
;; measurable. Carried inside the genome, it drifted until it mutated a single
;; case and evolution stalled.
;;
;; Part 2 makes M a short program over the rule. Its operations can read how the
;; organism develops: "mutate a case that fires early", "mutate a case that never
;; fires". Others make jumps that point mutation cannot: copy a case's outcome
;; onto another, swap two colors throughout the rule. M can also contain operations
;; that edit M itself, which is autoconstructive evolution in Spector's sense
;; (Spector and Robinson 2002), on a small scale. The other angles of the series
;; are in the [series overview](../03-evolvability-0/evolvability_0.html).
;;
;; Part 1 also left a question open: does an M inside the genome fail because it is
;; linked to the genome, or because nothing selects it? Mutator alleles in bacteria
;; succeed because clones compete. So this time the arms include a tournament
;; between lineages.

^:kindly/hide-code
(ns evolvability-2
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [scicloj.kindly.v4.kind :as kind]
            [wolframite.core :as wl]
            [ruliobiology.evolvability :as ev]
            [ruliobiology.evolvability-2 :as ev2]))

^:kindly/hide-code
(do (wl/start!)
    (wl/eval (str "Get[\"" (.getAbsolutePath (io/file "wl/Ruliobiology.wl")) "\"]"))
    :ready)

^:kindly/hide-code
(def result (ev/cached "out/evolvability-2.edn"))

^:kindly/hide-code
(def arm-names
  {:control "fixed Mut" :control-tour "fixed Mut + tournament"
   :linked "M inside each genome" :linked-tour "M inside each genome + tournament"
   :split "M as its own population" :fixed-late "fixed Mut = point late"
   :split-tour "M as its own population + tournament"
   :two-point "fixed Mut = two point mutations"
   :random-m "random M from the language, no selection"
   :replay-shuffled "evolved M's replayed, time shuffled"
   :replay-timed "evolved M's replayed at their time"
   :schedule "hand schedule: point early, then point late"})

^:kindly/hide-code
(def hard
  "The control run of section 5 (ruliobiology.evolvability-2b)."
  (ev/cached "out/evolvability-2b.edn"))

^:kindly/hide-code
(defn organism-uri [rule steps width]
  (wl/eval (format "OrganismDataURI[{%s}, 5, 1, %d, {1}, %d]"
                   (str/join ", " (vec (ev/table rule))) steps width)))

^:kindly/hide-code
(defn organism-figure
  "Image at one pixel per cell, caption on top (the organisms are tall)."
  [src caption]
  [:figure {:style {:margin 0 :flex "0 0 auto"}}
   [:figcaption {:style {:font-size "0.85rem" :color "#666" :text-align "center" :max-width "200px" :margin "0 auto .4rem"}} caption]
   [:img {:src src :style {:image-rendering "pixelated" :display "block" :margin "0 auto"}}]])

^:kindly/hide-code
(def strip-style
  {:display "flex" :flex-wrap "nowrap" :overflow-x "auto" :gap "1.5rem" :align-items "flex-start"
   :padding-bottom ".5rem"})

^:kindly/hide-code
(defn lineages [arm]
  (for [run (:runs result) :when (= arm (:arm run)) lin (:final run)] lin))

^:kindly/hide-code
(kind/md
 (str "Based on: commit "
      (str/trim (:out (sh/sh "git" "rev-parse" "--short" "HEAD")))
      ", " (str/trim (:out (sh/sh "date" "-Iseconds")))))

;; ## Findings
;;
;; - **An evolving M population beats Wolfram's operator, but most of that is not
;;   new.** A separate population of M's, selected by the improvements each
;;   produces, raises the median final lifetime from 816 to 1489. Wolfram already
;;   reports that other strategies "get to a given result in fewer adaptive steps,
;;   or … ultimately get further than our usual strategy ever does", above all
;;   several mutations per step, and that this does not change his conclusions
;;   ([2025, appendix](https://writings.stephenwolfram.com/2025/11/whats-special-about-life-bulk-orchestration-and-the-rulial-ensemble-in-biology-and-beyond/#appendix-different-adaptive-strategies);
;;   [2024, other adaptive evolution strategies](https://writings.stephenwolfram.com/2024/05/why-does-biological-evolution-work-a-minimal-model-for-biological-evolution-and-other-adaptive-processes/#other-adaptive-evolution-strategies)).
;;   The evolved M's carry 1.5 to 1.9 operations per attempt. Two point mutations
;;   per attempt alone reach 1155, and a random M from the same language 1172
;;   ([section 5](#5.-controls:-what-does-selection-on-m-add%3F)).
;; - **What selection on M adds is the mix of operations, about a quarter more
;;   lifetime.** Replaying the evolved M's in shuffled time order reaches 1463, as
;;   far as the evolving population itself and well beyond the random language
;;   (1172). The mix is mostly point mutations of cases that fire late or never,
;;   plus plain point mutations.
;; - **Timing does not matter.** The M population first favours point
;;   mutations of early cases, then of late ones. But replaying the evolved M's at
;;   the time they were held (1392) does no better than replaying them shuffled,
;;   and a hand-written switch from early to late cases does badly (601). A fixed
;;   late-case operator (314) fails for lack of the mix, not of the timing.
;; - **Possibly new: operators that read development make it conserved.** Wolfram
;;   finds early development conserved along a lineage and explains it by the
;;   subset of rule cases used early freezing under selection
;;   ([2026](https://writings.stephenwolfram.com/2026/10/endless-forms-most-beautiful-and-most-wonderful-ruliobiology-and-the-theoretical-foundations-of-biological-form/#conservation-of-development-in-rulioorganisms)).
;;   With his operator, the breakthroughs after attempt 500 share a median of 5
;;   initial rows; with the evolved M's 35, with the random language 26. Part of
;;   this holds by construction: a mutation of a case that does not fire in the
;;   first 30 steps cannot change them. The point is that selection on M picks
;;   such operators because they work better, so conservation can come from the
;;   mutation process as well as from selection on E.
;; - **An M carried inside the genome no longer collapses, but gains nothing**
;;   (median 717). Its main invention is a selfish operation: `dup` copies itself
;;   and fills M, the way transposons do.
;; - **Selecting E well matters most.** A tournament between lineages lifts every
;;   arm to the 2000-step cap. The approach is not new: Wolfram lists the same
;;   "collaborative" strategy, where paths are reset to the best found so far
;;   ([2025, appendix](https://writings.stephenwolfram.com/2025/11/whats-special-about-life-bulk-orchestration-and-the-rulial-ensemble-in-biology-and-beyond/#appendix-different-adaptive-strategies)).
;;   On top of it, an evolving M still gets there a bit faster (median 162 or 175
;;   attempts to lifetime 1000, against 226), but the replicate ranges overlap.

;; ## The organisms

;; The longest-lived final organism of each arm, one pixel per cell (scroll
;; sideways for all seven):

^:kindly/hide-code
(kind/hiccup
 (into [:div {:style strip-style}]
       (for [arm ev2/arms
             :let [lin (apply max-key :fit (lineages arm))]]
         (organism-figure (organism-uri (:rule lin) (inc (:fit lin)) 1)
                          (str (arm-names arm) ": lifetime " (:fit lin))))))

;; ## The model
;;
;; **Organisms (E)** are as in part 1: symmetric 5-color nearest-neighbor
;; cellular automaton rules with 74 free cases, grown from one cell, fitness =
;; lifetime (never dying or outliving 2000 steps scores 0). An attempt is
;; Wolfram's: mutate, and keep the mutant if lifetime does not drop. Every lineage
;; starts from the null rule.
;;
;; **The mutation language (M).** An M is a program of 1 to 8 operations, run in
;; order on a copy of the rule:
;;
;; | Operation | What it does |
;; |---|---|
;; | `[:point]` | one random case to a random other color: Wolfram's Mut |
;; | `[:point :unused]` | the same, on a case that never fires while the parent develops |
;; | `[:point :late]` | on a case that fires, but only after step 30 |
;; | `[:point :early]` | on a case that fires within the first 30 steps |
;; | `[:copy]` | copy one random case's outcome onto another case |
;; | `[:swap]` | swap the outcomes of two random cases |
;; | `[:recolor]` | swap two nonzero colors in every outcome of the rule |
;; | `[:dup]` | meta: duplicate a random operation in the child's M |
;; | `[:del]` | meta: delete a random operation from the child's M |
;; | `[:new]` | meta: replace a random operation in the child's M with a random one |
;;
;; The three class-restricted point mutations read the parent's development, so the
;; same M does different things to different organisms. A mutant identical to its
;; parent is not offered to selection: otherwise an M that does nothing would be
;; kept forever, since doing nothing never lowers lifetime.
;;
;; **Seven arms**, each 8 replicates of 32 lineages and 1500 attempts per lineage.
;; All M's except the fixed `point late` start as `[[:point]]`, Wolfram's Mut, so
;; those arms start from the control.
;;
;; | Arm | M | How M is selected |
;; |---|---|---|
;; | Fixed Mut | always `[[:point]]` | not at all |
;; | Fixed Mut + tournament | always `[[:point]]` | not at all; every 25 attempts the worst quarter of lineages (by lifetime) is replaced by copies of the best quarter |
;; | M inside each genome | each lineage carries its own M; the meta operations in M edit the child's copy, plus one random edit with probability 0.05 | only by being kept or thrown away with the rule mutation it produced |
;; | M inside each genome + tournament | as above | as above, plus the tournament: a lineage's M is copied along with its rule |
;; | M as its own population | 16 M's of rule operations only; each attempt pairs a random M with an E | by credit: every 25 rounds the worst quarter of M's (improvements per use) is replaced by edited copies of the best quarter |
;; | Fixed Mut = point late | always `[[:point :late]]`, the operation the split M's converge on | not at all |
;; | M as its own population + tournament | as the split arm | credit for M, plus the tournament for E |
;;
;; The fixed Mut with tournament separates two effects: whether the tournament
;; helps M, or simply helps evolution. The last two arms were added after the
;; first five had run. The fixed `point late` asks whether M has to keep evolving,
;; or whether finding one good operator is enough. The split arm with tournament
;; asks whether M still adds something once E is selected well. Each arm has its
;; own seeds, so the first five are unchanged by the addition.
;;
;; The simulator is plain Clojure
;; ([`evolvability_2.clj`](https://github.com/benjamin-asdf/ruliobiology/blob/main/src/ruliobiology/evolvability_2.clj)),
;; built on the lifetime code of part 1, seeded and reproducible.

(:config result)

;; ## Helpers

(defn quantile [xs q]
  (when (seq xs)
    (let [v (vec (sort xs))] (nth v (min (dec (count v)) (int (* q (count v))))))))

(defn median [xs] (quantile xs 0.5))

(def palette
  "Categorical slots in fixed order (validated light-mode palette)."
  ["#257de0" "#f47230" "#00b894" "#f2a600" "#ee7fac" "#008a17" "#6a4ce2" "#ec4647"])

(def colors
  "One fixed color per arm, the same in every chart."
  (zipmap ev2/arms palette))

(defn lines
  "Interactive line chart. entries: [[name color [[x y] ...]] ...].
  Hovering a line or its legend entry highlights it; hovering anywhere shows a
  crosshair with every series' value at that attempt."
  [entries y-label fmt]
  (let [names (mapv first entries)]
    (kind/vega-lite
     {:$schema "https://vega.github.io/schema/vega-lite/v5.json"
      :width 600 :height 320
      :background "white"
      :config {:view {:stroke nil}
               :axis {:gridColor "#eeeeee" :domainColor "#cccccc" :tickColor "#cccccc"
                      :labelColor "#666666" :titleColor "#444444" :titleFontWeight "normal"}
               :legend {:labelColor "#444444" :labelLimit 320}}
      :data {:values (for [[n _ pts] entries [x y] pts] {:series n :x x :y y})}
      :encoding {:x {:field "x" :type "quantitative" :title "mutation attempts"}}
      :layer
      [{:transform [{:pivot "series" :value "y" :groupby ["x"]}]
        :params [{:name "cross"
                  :select {:type "point" :fields ["x"] :nearest true :on "pointermove" :clear "pointerout"}}]
        :mark {:type "rule" :color "#999999" :strokeWidth 1}
        :encoding {:opacity {:condition {:param "cross" :empty false :value 0.7} :value 0}
                   :tooltip (into [{:field "x" :type "quantitative" :title "attempt"}]
                                  (for [n names] {:field n :type "quantitative" :format fmt}))}}
       {:params [{:name "hl"
                  :select {:type "point" :fields ["series"]
                           :on "pointerover[item() && item().mark.marktype === 'line']"
                           :clear "pointermove[!item() || (item().mark.marktype !== 'line' && item().mark.role !== 'legend-label' && item().mark.role !== 'legend-symbol')]"}
                  :bind {:legend "pointerover"}}]
        :mark {:type "line" :strokeWidth 2 :strokeCap "round"}
        :encoding {:y {:field "y" :type "quantitative" :title y-label}
                   :color {:field "series" :type "nominal"
                           :scale {:domain names :range (mapv second entries)}
                           :legend {:title nil :orient "right" :symbolType "stroke" :symbolStrokeWidth 3}}
                   :opacity {:condition {:param "hl" :empty true :value 1} :value 0.12}
                   :strokeWidth {:condition {:param "hl" :empty false :value 3.5} :value 2}}}]})))

(defn line-plot
  "One line per arm; series maps arm -> [[x y] ...]."
  [arms series y-label & [fmt]]
  (lines (for [a arms] [(arm-names a) (colors a) (series a)]) y-label (or fmt ".2f")))

(defn snapshots
  "Snapshots of one arm, pooled over replicates: attempt -> vector of snapshots."
  [arm]
  (group-by :attempt (for [run (:runs result) :when (= arm (:arm run)) s (:trajectory run)] s)))

;; ## 1. How fast does lifetime grow?
;;
;; Median lifetime over the 256 lineages of each arm:

(line-plot ev2/arms
           (into {} (for [a ev2/arms]
                      [a (for [[t ss] (sort-by key (snapshots a))]
                           [t (double (median (mapcat :fits ss)))])]))
           "median lifetime" ".0f")

(kind/table
 (for [a ev2/arms :let [fits (map :fit (lineages a))]]
   {:arm (arm-names a)
    :q25 (quantile fits 0.25) :median (median fits) :q75 (quantile fits 0.75)
    :max (apply max fits)
    :still-at-1 (count (filter #(<= (long %) 1) fits))}))

;; Attempts until a lineage first reaches a lifetime. "Reached" counts the
;; lineages that got there within 1500 attempts. In the tournament arms a lineage
;; can inherit a hit through a copy, so read their numbers as "this lineage slot
;; got there".

(kind/table
 (for [a ev2/arms t ev/thresholds
       :let [lins (lineages a)
             hits (keep #(get-in % [:first-hit t]) lins)]]
   {:arm (arm-names a) :lifetime t
    :reached (format "%d of %d" (count hits) (count lins))
    :median-attempts (median hits)}))

;; Lineages within a replicate are not independent in three of the arms (shared
;; M population, tournament). Per replicate, the median final lifetime:

(kind/table
 {:column-names (into ["arm"] (map #(str "rep " %) (range 1 9)))
  :row-vectors (for [a ev2/arms]
                 (into [(arm-names a)]
                       (for [run (filter #(= a (:arm %)) (:runs result))]
                         (median (map :fit (:final run))))))})

;; ## 2. What do the M's become?
;;
;; Share of each operation among all operations in the arm's M's at the end
;; (pooled over replicates), and the mean length of an M:

(def m-arms [:linked :linked-tour :split :split-tour])

(defn final-ms [arm]
  (if (#{:split :split-tour} arm)
    (mapcat :ms (filter #(= arm (:arm %)) (:runs result)))
    (map :m (lineages arm))))

(defn op-label [op] (str/join " " (map name op)))

(def all-ops (into ev2/rule-ops ev2/meta-ops))

(kind/table
 {:column-names (into ["operation"] (map arm-names m-arms))
  :row-vectors (concat
                (for [op all-ops]
                  (into [(op-label op)]
                        (for [a m-arms
                              :let [ops (mapcat identity (final-ms a))
                                    n (count (filter #{op} ops))]]
                          (format "%.2f" (/ (double n) (count ops))))))
                [(into ["mean length"]
                       (for [a m-arms :let [ms (final-ms a)]]
                         (format "%.2f" (/ (double (reduce + (map count ms))) (count ms)))))])})

;; Share of operations that are Wolfram's plain point mutation, over time:

(defn op-share-series [op]
  (into {} (for [a m-arms]
             [a (for [[t ss] (sort-by key (snapshots a))
                      :let [ops (mapcat identity (mapcat :ms ss))]]
                  [t (/ (double (count (filter #{op} ops))) (count ops))])])))

(line-plot m-arms (op-share-series [:point]) "share of plain point mutation")

;; Share of the development-reading operations (`point unused`, `point late`,
;; `point early`), over time:

(line-plot m-arms
           (into {} (for [a m-arms]
                      [a (for [[t ss] (sort-by key (snapshots a))
                               :let [ops (mapcat identity (mapcat :ms ss))]]
                           [t (/ (double (count (filter #(= 2 (count %)) ops))) (count ops))])]))
           "share of development-reading ops")

;; Mean length of M over time:

(line-plot m-arms
           (into {} (for [a m-arms]
                      [a (for [[t ss] (sort-by key (snapshots a))
                               :let [ms (mapcat :ms ss)]]
                           [t (/ (double (reduce + (map count ms))) (count ms))])]))
           "mean length of M")

;; Share of meta operations (`dup`, `del`, `new`) in the autoconstructive arms:

(line-plot [:linked :linked-tour]
           (into {} (for [a [:linked :linked-tour]]
                      [a (for [[t ss] (sort-by key (snapshots a))
                               :let [ops (mapcat identity (mapcat :ms ss))]]
                           [t (/ (double (count (filter ev2/meta-op? ops))) (count ops))])]))
           "share of meta ops")

;; ## 3. Which operations produce the improvements?
;;
;; Every improvement is credited to each distinct rule operation of the M that
;; produced it, counted over the final lineages. An M with several operations
;; credits all of them, so the shares can add up to more than 1.

(kind/table
 {:column-names (into ["operation"] (map arm-names ev2/arms))
  :row-vectors (for [op ev2/rule-ops]
                 (into [(op-label op)]
                       (for [a ev2/arms
                             :let [lins (lineages a)
                                   total (reduce + (map :improved lins))
                                   n (reduce + (keep #(get-in % [:improved-by op]) lins))]]
                         (if (pos? total) (format "%.2f" (/ (double n) total)) "–"))))})

;; The most common final M's in each arm:

(kind/table
 (for [a m-arms
       [m n] (take 5 (sort-by val > (frequencies (final-ms a))))]
   {:arm (arm-names a) :M (str/join ", " (map op-label m)) :count n}))

;; ## 4. Is one operator enough?
;;
;; The split M's end up dominated by `point late`. If that one operator were all
;; that mattered, a fixed Mut of `[[:point :late]]` would do as well. It does not:

(kind/table
 (for [a [:control :fixed-late :split]
       :let [fits (map :fit (lineages a))
             hits (keep #(get-in % [:first-hit 1000]) (lineages a))]]
   {:arm (arm-names a) :median-lifetime (median fits)
    :reach-1000 (format "%d of 256" (count hits))
    :median-attempts-to-1000 (median hits)}))

;; Share of each operation in the split arm's M population over time:

(lines (for [[op c] (map vector ev2/rule-ops palette)]
         [(op-label op) c
          (for [[t ss] (sort-by key (snapshots :split))
                :let [ops (mapcat identity (mapcat :ms ss))]]
            [t (/ (double (count (filter #{op} ops))) (count ops))])])
       "share of operations" ".2f")

;; `point early` peaks first (34% of operations at attempt 100), and `point late`
;; takes over from attempt 500 on. While an organism dies within 30 steps, every
;; case it uses is early, so early development is what there is to improve. Once
;; it lives longer, changes to the early part mostly break what works, and the
;; gains move to the late part. A fixed `point late` misses the first stage (while
;; no case is late yet, it falls back to plain point mutation, and once some are,
;; it never touches the early cases again): when
;; its organism's early development is poor, it can never repair it. The lineages
;; whose early development happens to be good climb fast (the 59 that reach
;; lifetime 1000 do so in a median of 437 attempts, faster than the fixed Mut's
;; 741), and the rest are stuck. Whether the shift over time matters, or only the
;; mix of operations, is what the controls of the next section test.

;; ## 5. Controls: what does selection on M add?
;;
;; The split arm beats the fixed Mut, but it differs from it in three ways at once:
;; its M's make more than one change per attempt (1.5 to 1.9 operations on
;; average), they draw from a richer language, and they are selected. Wolfram
;; already reports that several mutations per step help
;; ([2025, appendix](https://writings.stephenwolfram.com/2025/11/whats-special-about-life-bulk-orchestration-and-the-rulial-ensemble-in-biology-and-beyond/#appendix-different-adaptive-strategies)).
;; Five controls take the ingredients apart, none of them with selection on M
;; ([code](https://github.com/benjamin-asdf/ruliobiology/blob/main/src/ruliobiology/evolvability_2b.clj)):
;;
;; - **two point mutations:** a fixed Mut that makes two point mutations per
;;   attempt: more changes, no language.
;; - **random M from the language:** every attempt draws a fresh M of one or two
;;   random operations: the language and the number of changes.
;; - **evolved M's replayed, time shuffled:** every attempt draws an M from all the
;;   M's the split run of the same replicate ever held: the evolved mix, without
;;   its timing.
;; - **evolved M's replayed at their time:** every attempt draws an M from what that
;;   split run held at the same attempt: mix and timing, but no feedback from the
;;   lineages at hand.
;; - **hand schedule:** point early for the first 200 attempts, point late after.
;;
;; Same testbed, 8 replicates of 32 lineages each, 1500 attempts.

^:kindly/hide-code
(def control-arms
  [:control :two-point :random-m :replay-shuffled :replay-timed :split :schedule :fixed-late])

^:kindly/hide-code
(defn finals [arm]
  (or (get-in hard [:finals arm])
      (vec (for [run (:runs result) :when (= arm (:arm run))] (mapv :fit (:final run))))))

^:kindly/hide-code
(defn first-hits [arm]
  (or (get-in hard [:first-hits arm])
      (vec (for [run (:runs result) :when (= arm (:arm run))] (mapv :first-hit (:final run))))))

(kind/table
 {:column-names ["arm" "median final lifetime" "replicate medians, min to max"
                 "reach 1000" "median attempts to 1000"]
  :row-vectors
  (for [a control-arms
        :let [fs (apply concat (finals a))
              reps (sort (map median (finals a)))
              hits (keep #(get % 1000) (apply concat (first-hits a)))]]
    [(arm-names a) (median fs) (str (first reps) " to " (last reps))
     (format "%d of 256" (count hits)) (median hits)])})

;; Two point mutations per attempt already take the median from 816 to 1155, and
;; the random language adds little to that (1172). This part is Wolfram's
;; observation again. The evolved mix, replayed in shuffled order, reaches 1463,
;; about as far as the evolving population (1489): selection on M found a better
;; mix of operations, and that is all it found. Timing adds nothing: replayed at
;; their time the M's reach 1392, and the hand schedule, early cases first, does
;; worse than Wolfram's operator. The shift from early to late cases in section 4
;; is a record of the population's history, not the cause of its success.
;;
;; **Conserved development.** Wolfram's measure from
;; [Endless Forms](https://writings.stephenwolfram.com/2026/10/endless-forms-most-beautiful-and-most-wonderful-ruliobiology-and-the-theoretical-foundations-of-biological-form/#conservation-of-development-in-rulioorganisms):
;; for each lineage, the number of initial rows of development (up to 60) that all
;; its breakthrough rules from attempt 500 on share, together with the rule it held
;; at attempt 500. Lineages with no breakthrough after attempt 500 are left out.

(kind/table
 {:column-names ["arm" "median conserved rows" "lineages measured"]
  :row-vectors
  (for [a control-arms
        :let [ds (keep :depth (apply concat (get-in hard [:conservation a])))]]
    [(arm-names a) (median ds) (count ds)])})

;; Wolfram's operator conserves a median of 5 rows, two point mutations 7. The
;; arms with class-targeted operations conserve far more, except the fixed
;; late-case operator (see below): 26 for the random
;; language, 31 to 35 for the evolved M's, 60 (the whole window) for the hand
;; schedule, which after attempt 200 only touches late cases. Some of this holds by
;; construction: a case that does not fire in the first 30 steps cannot change
;; them, so `point late` and `point unused` leave those rows alone. What is not by
;; construction is that selection on M favours these operations, and that among
;; the arms without hand-made rules (fixed Mut, two point mutations, random
;; language, evolved M's) more conservation goes with longer lifetimes. The hand
;; schedule conserves most and evolves badly. The fixed late-case operator
;; conserves least: its stuck organisms die within 30 steps, so every case they use
;; fires early and it falls back to plain point mutation. Wolfram explains conservation by the early
;; rule cases freezing under selection on E. Here it can also come from the
;; mutation process, because sparing early development pays.

;; ## What it shows
;;
;; - **Better operators than Wolfram's exist, but that is not new.** Wolfram
;;   reports it himself, for several mutations per step and other strategies, and
;;   finds it does not change his conclusions
;;   ([2025, appendix](https://writings.stephenwolfram.com/2025/11/whats-special-about-life-bulk-orchestration-and-the-rulial-ensemble-in-biology-and-beyond/#appendix-different-adaptive-strategies)).
;;   Most of the split arm's gain comes from making more than one change per
;;   attempt (section 5).
;; - **Selection on M finds a better mix of operations.** The evolved M's,
;;   replayed without their timing, reach 1463 against 1172 for random M's from the
;;   same language. That is the part selection on M contributes.
;; - **An M population with credit now speeds evolution up.** The split arm
;;   reaches a median final lifetime of 1489, against 816 for the fixed Mut. Its
;;   lineages reach lifetime 1000 in a median of 526 attempts against 741, and 172
;;   of 256 get there against 111. Seven of its eight replicate medians lie above
;;   every replicate median of the control; the one exception, 1112, is just below
;;   the control's best, 1146. In part 1 the same arm, with a parametric M, learned
;;   nothing measurable.
;; - **What it learned: mutate where development is late.** Plain point mutation,
;;   the starting point, is down to 16% of the split M's operations. `point late`,
;;   a point mutation on a case that fires only after step 30, is up to 45%, and
;;   `point late` alone is the most common final M. `point early` is rare (4%),
;;   although it shares in about half of all improvements (47%). It looks like a
;;   two-sided operation: it gains a lot when it works and breaks the organism
;;   otherwise, and the credit per use favours the safer late cases. This is the
;;   pattern Wolfram describes as conserved early development, here produced as a
;;   preference of M rather than observed in E. It works only because the operation
;;   reads each organism's own development, which a parametric M could not.
;; - **One operator is not enough, but no schedule is needed.** The preference
;;   shifts from early to late cases as the organisms grow older, and the fixed
;;   `point late` operator, the end point of that shift, does worse than
;;   Wolfram's (median 314 against 816). Yet the evolved M's replayed in shuffled
;;   order do as well as the evolving population, and a hand schedule from early
;;   to late cases does badly. What `point late` alone lacks is the rest of the mix.
;; - **Conserved development may come from the mutation process.** Operators
;;   that read development leave a median of 26 to 35 initial rows unchanged over
;;   a lineage's later breakthroughs, against 5 for Wolfram's operator. Wolfram
;;   explains conservation by selection on E; here selection on M also favours
;;   operators that spare early development. This is the one finding of this post
;;   that I have not found in Wolfram's biology posts.
;; - **With a tournament, the M population still helps a little.** Median
;;   attempts to lifetime 1000: 162 against 226 for the fixed Mut with tournament
;;   (per replicate 120 to 207 against 89 to 289). Like the linked M with a
;;   tournament, an edge with overlapping ranges, measured before the cap hides
;;   every difference.
;; - **An M inside the genome no longer collapses, but it does not help either.**
;;   Median final lifetime 717 against 816, and 98 against 111 lineages reach
;;   lifetime 1000. The part 1 collapse came from M concentrating its weight on a
;;   single case. The language cannot express that: every point operation draws its
;;   case at random, within a class at most.
;; - **A selfish operation takes over.** `dup` duplicates an operation in the
;;   child's M, and it can duplicate itself. Nothing on the rule side pays for it:
;;   it never changes the rule, so it is never rejected. It ends up as 31% of all
;;   operations in the linked arm and 54% with the tournament, and M's grow to
;;   the length cap of 8 (mean length 5.2 and 6.2). This is the copy-and-paste
;;   logic of transposons. Once an M is full, `dup` also freezes it, because no
;;   operation can be inserted any more.
;; - **The tournament dominates everything else.** Copying the best quarter of
;;   lineages over the worst quarter every 25 attempts takes the fixed Mut from a
;;   median of 816 to 1971, and every lineage reaches lifetime 1000 (median 226
;;   attempts). That repeats the Push benchmarks of part 1: how E is selected
;;   matters more than anything M does. Both tournament arms run into the cap of
;;   2000 steps, so their final lifetimes cannot be compared, only the time to get
;;   there.
;;   The approach is not new: Wolfram lists the same "collaborative" strategy,
;;   paths reset every so often to the best found so far, among those that "can
;;   have significant effects" in particular cases
;;   ([2025, appendix](https://writings.stephenwolfram.com/2025/11/whats-special-about-life-bulk-orchestration-and-the-rulial-ensemble-in-biology-and-beyond/#appendix-different-adaptive-strategies)).
;; - **With a tournament, M inside the genome gives a small edge.** Median attempts
;;   to lifetime 1000: 175 against 226 for the fixed Mut with tournament, and per
;;   replicate 112 to 260 against 89 to 289. The ranges overlap. In 5 of the 8
;;   replicates the tournament fixes a single M in all 32 lineages, so this is 8
;;   data points, not 256. Four of those five fixed M's contain `point late`.
;;   This is the bacterial setting where mutator alleles win, and it answers part
;;   1's open question in part: an M linked to the genome can be selected once
;;   lineages compete, though here the effect is small.
;; - **At the ceiling, M drifts to neutral.** In the other 3 tournament replicates
;;   the lineages sit just below the cap, where no improvement is possible and
;;   only neutral mutants are kept. In two of them nearly every M consists of
;;   `point unused`, the one operation that is always neutral, padded with `dup`;
;;   the third is a mix of `point unused` and `point late`. That is the part 1 collapse in a new form:
;;   when selection can only say "don't get worse", it selects M for robustness,
;;   not for evolvability.

;; ## Speculation: the genome as a parliament
;;
;; This section is conjecture, not a result. `dup` is a selfish element: it
;; spreads because it copies itself, not because it helps the organism. In real
;; genomes such elements do not go unanswered. In primates, the KRAB zinc finger
;; genes ZNF91 and ZNF93 evolved to repress the L1 and SVA retrotransposons, and
;; one L1 subfamily escaped ZNF93 by losing its binding site
;; ([Jacobs et al. 2014](https://pmc.ncbi.nlm.nih.gov/articles/PMC4268317/)).
;; Take the logic of `dup` one step further, then: once selfish operations exist,
;; countermeasures pay, and the genome becomes a system of checks and balances
;; that evolved, not one that was designed.
;;
;; There are several pictures of what such a genome is:
;;
;; - **A robot.** Dawkins' "gigantic lumbering robot": the organism as a machine
;;   whose parts serve the same genes. David Haig, in *From Darwin to Derrida*
;;   (2020), rejects this as misleading, because unlike machines, organisms are
;;   marked by conflict between their parts
;;   ([Clarke's review](https://journals.uvic.ca/index.php/pir/article/view/20222)).
;; - **A parliament.** Egbert Leigh's "parliament of genes" (1971): an element that
;;   cheats harms all the others, so the majority evolves to suppress it. Scott
;;   and West modelled this and found that even large potential conflict often
;;   has negligible effect on the individual
;;   ([Scott and West 2019](https://doi.org/10.1038/s41467-019-13169-3)).
;; - **An arms race.** No settlement, only escalation: suppressors, escapes, new
;;   suppressors, as with ZNF93 and L1.
;; - **Domestication.** The host turns the selfish element into something useful.
;;   For the KRAB zinc fingers, Ecco, Imbeault and Trono argue that "an arms race
;;   turned into a massive enterprise of domestication"
;;   ([2017](https://pmc.ncbi.nlm.nih.gov/articles/PMC7117961/)).
;; - **A divided self.** Haig's analogy: conflict within the genome is like
;;   conflict within a person's mind, which puts the organism as one autonomous
;;   agent in doubt ([Okasha's review](https://pmc.ncbi.nlm.nih.gov/articles/PMC8429164/)).
;;   This fits my own view of psychology, where the mind is a population of
;;   neuronal replicators: ensembles of neurons that "want to be active", and the
;;   simplest selfish one, "activate everybody", is an epileptic seizure
;;   ([Neuronal Ensemble Memetics](https://benjamin-schwerdtner.de/neuronal-ensemble-memetics-best-of.html)).
;;   One mechanism I proposed for dreams works like a parliament: try out subsets
;;   of cognition and reward the smallest one that still predicts, which punishes
;;   the selfish memes that did not contribute
;;   ([Dreams, Subsets and Neuronal Replicators](https://benjamin-schwerdtner.de/dreams-and-neuronal-replicators.html)).
;;   `dup` in M, selfish genes in the genome and selfish memes in the mind would
;;   then be the same problem at three levels.
;;
;; The mutation language can tell these apart. Give M an operation that acts on
;; other operations, for instance one that deletes a `dup` from the child's M,
;; and let it evolve. If suppressors spread and `dup` falls back, that is the
;; parliament; if `dup` variants appear that the suppressor cannot see, and the
;; two cycle, that is the arms race; if `dup` ends up copying useful operations
;; and stays, that is domestication. In this run nothing could answer `dup`,
;; because it cost the rule nothing. Whether a defence evolves at all should
;; depend on whether `dup` hurts the lineage, for instance by filling M and
;; freezing it, and on whether lineages compete.

;; ## Loose threads
;;
;; - **Raise the cap.** The tournament arms saturate at 2000 steps. A higher cap,
;;   or an open-ended measure, is needed to compare them on final lifetime.
;; - **Why late and not unused?** `point unused` mutations are always neutral, so
;;   they never improve anything directly, but they prepare the rule for later
;;   mutations. The split M's keep 13% of them. Whether that is preparation or noise
;;   needs a knock-out: the same M's with `point unused` removed.
;; - **`dup` with a cost.** Give each operation of M a small cost, for instance
;;   in the tournament ranking, and see whether `dup` still spreads.
;; - **Part 3: M reads marks.** `point late` is a crude proxy for "spare the
;;   conserved part". The next step is the mark-reading M from the overview: M sees
;;   how long each case has gone unchanged and can learn to protect old cases
;;   directly.

;; ## References
;;
;; - Spector, L. and Robinson, A. (2002). Genetic programming and autoconstructive evolution with the Push programming language. *Genetic Programming and Evolvable Machines* 3, 7–40.
;; - Wolfram, S. (2024). [Why Does Biological Evolution Work? A Minimal Model for Biological Evolution and Other Adaptive Processes](https://writings.stephenwolfram.com/2024/05/why-does-biological-evolution-work-a-minimal-model-for-biological-evolution-and-other-adaptive-processes/).
;; - Wolfram, S. (2025). [What's Special about Life? Bulk Orchestration and the Rulial Ensemble in Biology and Beyond](https://writings.stephenwolfram.com/2025/11/whats-special-about-life-bulk-orchestration-and-the-rulial-ensemble-in-biology-and-beyond/), appendix "Different Adaptive Strategies".
;; - Wolfram, S. (2026). [Endless Forms Most Beautiful and Most Wonderful: Ruliobiology and the Theoretical Foundations of Biological Form](https://writings.stephenwolfram.com/2026/10/endless-forms-most-beautiful-and-most-wonderful-ruliobiology-and-the-theoretical-foundations-of-biological-form/).
