;; # The space of all possible recombination schemes
;;
;; ## Sex and symbiogenesis in ruliobiology, by enumeration
;;
;; In Wolfram's minimal model of evolution an organism is a cellular automaton
;; rule, its form is the pattern the rule grows from one cell, and its fitness is
;; how long that pattern lives. Variation is one random point mutation at a time.
;; Biology has two more ways to make a new genome, and both take two parents.
;; Sex recombines two genomes. Symbiogenesis merges two whole organisms into one.
;; They are angles 3 and 4 of the
;; [series overview](../03-evolvability-0/evolvability_0.html).
;;
;; A point mutation needs no design decision. Recombination does: *which* parts
;; come from which parent? Instead of picking one scheme, this post does what
;; Wolfram does with programs
;; ([Games between Programs](https://writings.stephenwolfram.com/2026/06/games-between-programs-the-ruliology-of-competition/),
;; 2026): take a class of schemes small enough to list completely, run every one
;; of them, and look at what is there.
;;
;; "All possible" is meant in three steps. First, three hand-picked families of
;; schemes, each listed completely (4,311 schemes). They are not all schemes: for
;; one pair of parents there are 2^74 ways to copy 74 cases from one or the
;; other. Second, for pairs of close relatives, every child that any scheme at
;; all could produce: all 2^d ways to mix two genomes that differ in d cases.
;; Third, every small program: all finite-state machines up to a size, scored
;; against those complete tables.

^:kindly/hide-code
(ns recombination
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [scicloj.kindly.v4.kind :as kind]
            [wolframite.core :as wl]
            [ruliobiology.evolvability :as ev]
            [ruliobiology.recombination :as rc]
            [ruliobiology.recombination-complete :as rcc]
            [ruliobiology.recombination-summary :as rs])
  (:import (java.awt.image BufferedImage)
           (java.io ByteArrayOutputStream)
           (java.util Base64)
           (javax.imageio ImageIO)))

^:kindly/hide-code
(do (wl/start!)
    (wl/eval (str "Get[\"" (.getAbsolutePath (io/file "wl/Ruliobiology.wl")) "\"]"))
    :ready)

^:kindly/hide-code
(def result
  "The two final runs; RECOMBINATION_DEV=1 renders from the dev caches."
  (if (System/getenv "RECOMBINATION_DEV")
    (rs/loaded "out/recombination-dev.edn" "out/recombination-evolution-dev.edn")
    (rs/loaded "out/recombination.edn" "out/recombination-evolution.edn")))

^:kindly/hide-code
(def complete
  "The complete tables of cousin pairs and the machine scores."
  (rc/cached (if (System/getenv "RECOMBINATION_DEV")
               "out/recombination-complete-dev.edn"
               "out/recombination-complete.edn")))

^:kindly/hide-code
(def parents (:parents result))

^:kindly/hide-code
(def pairs (:pairs result))

^:kindly/hide-code
(kind/md
 (str "Based on: commit "
      (str/trim (:out (sh/sh "git" "rev-parse" "--short" "HEAD")))
      ", " (str/trim (:out (sh/sh "date" "-Iseconds")))))


;; ## Findings
;;
;; - **A child that outlives both parents is rare under every scheme.** 4,311
;;   schemes were each applied to 552 crosses. 4,002 of them never produce such a
;;   child. The best cut does it in 9 of 552 crosses (1.6%), the best dominance
;;   scheme in 6. Uniform crossover, the usual default, never does in 17,664
;;   children. One point mutation of the better parent does it 0.055% of the time.
;; - **Most hybrids never die.** Between 57% and 68% of all children, depending on
;;   the family, grow forever, which this model scores as fitness 0. A cross
;;   breaks an organism far more often than it shortens its life.
;; - **Listing every child of a pair gives the same picture.** For 22 pairs of
;;   cousins that differ in 2 to 12 cases, all 12,964 possible children were
;;   grown. With every pair weighted equally, 58% of the children never die and
;;   2.8% outlive both parents. Half of the pairs (11 of 22) have no child at all
;;   that outlives both.
;; - **Mature lineages have almost nothing to gain from a cousin, but the rare
;;   gain is large.** Of seven pairs whose parents both live longer than 100
;;   steps, four have no child that outlives both. The other three have 1 of
;;   256, 2 of 1,024 and 4 of 2,048, and those children reach lifetimes of 1,436,
;;   1,592 and 1,441 from parents at 1,121 and 495, 1,273 and 181, 526 and 229.
;; - **No small program finds the good children.** All 104,330 blind machines
;;   with up to 5 states and all 65,552 usage-reading machines with up to 2
;;   states were scored against the complete tables. Every class averages below
;;   a random mask (2.8%). The best machine of a class gains in at most 7 of 44
;;   crosses; chosen on one half of the pairs and scored on the other, it gains
;;   in 0 to 3 of about 22, which this sample cannot tell from chance.
;; - **The sibling crosses of the first part say little.** 15 of the 24 sibling
;;   pairs there have identical genomes: the founders had stalled and nothing was
;;   accepted in 500 more attempts. Crosses between strangers give a child the
;;   recipient would keep in 5% to 16% of cases; the cousin tables, not the
;;   sibling crosses, are the test of relatedness.
;; - **The gains that exist are not hybrids.** In the cut family most of them come
;;   from a donor that is itself almost empty or short-lived, and the best cut
;;   changes 2.3 cases of the recipient on average. That is a mutation of two or
;;   three cases at once, with another genome as the source of the new outcomes.
;; - **Symbiogenesis as the overview planned it is exactly neutral, and there is
;;   no room for it.** Taking B's outcomes on cases that A never uses cannot
;;   change A's pattern: the child has A's lifetime in all 552 crosses. And 19 of
;;   the 24 evolved parents use every one of their 74 cases, so there are no
;;   unused cases left to hold a second program.
;; - **Inside evolution, copying beats recombining.** With one attempt in five
;;   spent on a cross, the median final lifetime goes from 854 (point mutation
;;   only) to 1,382 with uniform crossover. But a plain copy of the other
;;   lineage, which is selection and not recombination, reaches 1,642. About a
;;   third of uniform crossover's successful crosses (275 of 808) outlive both
;;   parents, so some recombination does happen there.
;; - **The schemes that win the enumeration lose in evolution.** The best cut
;;   (median 524), the best dominance scheme (145) and the best usage scheme
;;   (690) all end below the hill climber (854). Their scores rest on a handful
;;   of crosses between 24 particular organisms.
;; - **Possibly real: the neutral merge helps a little.** The merge arm, whose
;;   crosses can never change a lifetime, ends at a median of 1,075 against 854,
;;   and 6 of its 8 replicate medians lie above every replicate median of the
;;   control. Its point mutations succeed more often (1.05% against 0.68%). That
;;   fits the idea that foreign outcomes in unused cases are raw material for
;;   later mutations, but 8 replicates of one setup do not establish it.

;; ## Drawing helpers
;;
;; The figures follow Wolfram's conventions: every scheme is a small icon, whole
;; families are shown at once as arrays of icons, and rankings are sorted curves.

(def organism-colors ["#ffffff" "#e8a33d" "#c2410c" "#1d4ed8" "#15803d"])

(def frame "#9a9a9a")

(def ink "#555555")

(def series-colors
  "Wolfram's default plot colors."
  {:cut "#5e81b5" :dominance "#e19c24" :usage "#8fb032"
   :uniform "#eb6235" :mutation "#8778b3"})

(defn svg [w h & body]
  (into [:svg {:xmlns "http://www.w3.org/2000/svg" :width w :height h
               :viewBox (str "0 0 " w " " h)
               :style {:display "block" :max-width "100%" :height "auto" :font-family "sans-serif"}}]
        body))

(defn rect [x y w h fill & [stroke]]
  [:rect (cond-> {:x x :y y :width w :height h :fill fill}
           stroke (assoc :stroke stroke :stroke-width 0.5))])

(defn label [x y text & [opts]]
  [:text (merge {:x x :y y :font-size 10 :fill ink} opts) text])

(defn heat
  "White through orange to dark red, for a value in [0, 1]."
  [v]
  (let [stops [[255 255 255] [253 224 178] [244 163 64] [194 65 12] [92 26 4]]
        x (* (max 0.0 (min 1.0 (double v))) (dec (count stops)))
        i (min (- (count stops) 2) (int x))
        f (- x i)]
    (apply format "#%02x%02x%02x"
           (map (fn [a b] (int (Math/round (+ (double a) (* f (- (double b) (double a)))))))
                (nth stops i) (nth stops (inc i))))))

(defn scaled
  "v as a share of top; 0 when top is 0."
  [v top]
  (if (zero? (double top)) 0.0 (/ (double v) (double top))))

(defn strip
  "A genome (or any per-case sequence) as a row of cells."
  [values color x y cell]
  (into [:g]
        (map-indexed (fn [i v] (rect (+ x (* i cell)) y cell cell (color v) "#cccccc")) values)))

(defn usage-icon
  "A usage scheme as a 3x3 array: row = how A uses the case (never, late,
  early), column = how B uses it; black = the child takes B's outcome."
  [id x y cell]
  (into [:g]
        (concat
         (for [ua (range 3) ub (range 3)]
           (rect (+ x (* ub cell)) (+ y (* ua cell)) cell cell
                 (if (bit-test (long id) (rc/usage-bit ua ub)) "#222222" "#ffffff")))
         [[:rect {:x x :y y :width (* 3 cell) :height (* 3 cell) :fill "none" :stroke frame :stroke-width 0.6}]])))

(defn dominance-icon
  "A dominance scheme as a 5x5 array: cell (p, q) shows the color the child
  gets when one parent has p and the other q."
  [id x y cell]
  (into [:g]
        (concat
         (for [p (range ev/k) q (range ev/k)
               :let [winner (if (= p q)
                              p
                              (let [lo (min p q) hi (max p q)]
                                (if (bit-test (long id) (long (rc/color-pair-index [lo hi]))) hi lo)))]]
           (rect (+ x (* q cell)) (+ y (* p cell)) cell cell (organism-colors winner)))
         [[:rect {:x x :y y :width (* 5 cell) :height (* 5 cell) :fill "none" :stroke frame :stroke-width 0.6}]])))

(defn cut-icon
  "A cut scheme as the genome with B's stretch in black."
  [i j x y w h]
  [:g
   (rect x y w h "#ffffff")
   (rect (+ x (* w (/ (double i) rc/n))) y (* w (/ (double (- j i)) rc/n)) h "#222222")
   [:rect {:x x :y y :width w :height h :fill "none" :stroke frame :stroke-width 0.6}]])

(defn scheme-name [[family x y]]
  (case family :cut (str "cut " x "–" y) :dominance (str "dominance " x) :usage (str "usage " x)))

(defn percent [v] (format "%.1f%%" (* 100.0 (double v))))

(defn organism-uri [rule steps width]
  (wl/eval (format "OrganismDataURI[{%s}, 5, 1, %d, {1}, %d]"
                   (str/join ", " (vec (ev/table rule))) steps width)))

(defn organism-image
  "The pattern of a rule, scaled to a fixed height (short patterns: at most 8
  pixels per cell)."
  [rule lifetime height]
  [:img {:src (organism-uri rule (inc (long lifetime)) 1)
         :style {:height (str (min (long height) (* 8 (inc (long lifetime)))) "px") :width "auto" :display "block" :margin "0 auto"
                 :image-rendering "pixelated" :border (str "0.5px solid " frame)}}])

(defn captioned [caption body]
  [:figure {:style {:margin 0 :flex "0 0 auto"}}
   body
   [:figcaption {:style {:font-size "0.75rem" :color "#666" :text-align "center" :margin-top ".25rem"}} caption]])

(def row-style
  {:display "flex" :flex-wrap "wrap" :gap "0.8rem" :align-items "flex-end"})

;; ## The parents
;;
;; Schemes need genomes to act on. The parents are organisms found by Wolfram's
;; own procedure: start from the null rule, try point mutations, keep one when
;; the lifetime does not drop. Eight founder lineages run for 1,000 attempts.
;; Each is then forked into three siblings that run on separately for 500
;; attempts. That gives 24 parents in 8 families, so pairs come in two kinds:
;; siblings and strangers.

(:config result)

;; One row per family, the three siblings side by side, each with its lifetime:

^:kindly/hide-code
(kind/hiccup
 (into [:div]
       (for [family (partition-by :family parents)]
         (into [:div {:style (assoc row-style :margin-bottom "1rem")}]
               (for [p family]
                 (captioned (str (:fit p)) (organism-image (:rule p) (:fit p) 150)))))))

;; The genomes themselves: 74 cases each, colored by outcome. Below each genome,
;; how development uses the case: white = never fires, grey = fires only after
;; step 30, black = fires within the first 30 steps.

^:kindly/hide-code
(kind/hiccup
 (let [cell 8 gap 26]
   (svg (+ 60 (* rc/n cell)) (* gap (count parents))
        (for [[i p] (map-indexed vector parents)]
          [:g
           (label 0 (+ 9 (* i gap)) (str "family " (inc (:family p))) {:font-size 9})
           (strip (:rule p) organism-colors 56 (* i gap) cell)
           (strip (:usage p) ["#ffffff" "#b5b5b5" "#222222"] 56 (+ cell 1 (* i gap)) cell)]))))

^:kindly/hide-code
(def related (rs/pair-indices result #(rs/related? result %)))

^:kindly/hide-code
(def unrelated (rs/pair-indices result #(not (rs/related? result %))))

;; How far apart the genomes are, in cases with different outcomes. The sibling
;; mean hides a split: most sibling pairs are identical, because their founder
;; had stalled and no mutation was accepted in the 500 attempts after the fork.

^:kindly/hide-code
(kind/md
 (let [distances (map #(rs/hamming result (nth pairs %)) (filter #(let [[i j] (nth pairs %)] (< i j)) related))]
   (format "Of the %d sibling pairs, %d have identical genomes; the others differ in %s cases."
           (count distances) (count (filter zero? distances))
           (str/join ", " (sort (remove zero? distances))))))

(kind/table
 [{:pairs "siblings" :count (count related)
   :mean-differing-cases (format "%.1f" (rs/mean (map #(rs/hamming result (nth pairs %)) related)))}
  {:pairs "strangers" :count (count unrelated)
   :mean-differing-cases (format "%.1f" (rs/mean (map #(rs/hamming result (nth pairs %)) unrelated)))}])

;; ## What a recombination scheme is
;;
;; A scheme is a deterministic program. It gets a recipient A and a donor B and
;; writes the child case by case, each outcome copied from A or from B. No
;; outcome is invented, which is what separates recombination from mutation. The
;; three families differ in what the program is allowed to read:
;;
;; | Family | Reads | A scheme is | Number |
;; |---|---|---|---|
;; | cut | the position of the case | a stretch [i, j) of the genome taken from B | 2,775 |
;; | dominance | the two outcomes | for each of the 10 pairs of colors, the one that wins | 1,024 |
;; | usage | how each parent's development uses the case | for each of the 3 × 3 combinations of never, late, early: A or B | 512 |
;;
;; The cut family is the textbook one- and two-point crossover. It depends on
;; the order of the cases along the genome, which here is the order of the
;; neighborhoods as base-5 numbers. The dominance family is what diploid genetics
;; calls dominance, made into the whole scheme: a child gets orange wherever one
;; parent says orange and the other says blue. The usage family reads
;; development, like the mutation language of
;; [part 2](../03-evolvability-2/evolvability_2.html).
;;
;; Symbiogenesis, as the series overview sketched it, is a member of the usage
;; family: "a merged rule can take A's outcomes on A's cases and B's on B's".
;; So are cloning A, cloning B, and 509 others.

^:kindly/hide-code
(defn best-pair
  "Index of the pair where the scheme's child gains most over the better parent."
  [scheme]
  (let [row (nth (:lifetimes result) (.indexOf ^java.util.List (:schemes result) scheme))]
    (apply max-key (fn [p] (let [[i j] (nth pairs p)]
                             (- (long (nth row p)) (max (rs/fit result i) (rs/fit result j)))))
           (range (count pairs)))))

^:kindly/hide-code
(defn cross-figure
  "One cross in full: the two genomes, which parent each case came from, the
  child genome, and the three patterns."
  [scheme]
  (let [[i j] (nth pairs (best-pair scheme))
        a (nth parents i) b (nth parents j)
        kid (rc/child scheme a b)
        l (ev/fitness kid (:cap (:config result)))
        cell 8 x0 64
        source (mapv (fn [p q c] (cond (= p q) 0 (= c q) 2 :else 1)) (:rule a) (:rule b) kid)]
    [:div {:style {:margin-bottom "1.5rem"}}
     (svg (+ x0 (* rc/n cell)) 58
          (label 0 9 "A") (strip (:rule a) organism-colors x0 0 cell)
          (label 0 22 "B") (strip (:rule b) organism-colors x0 13 cell)
          (label 0 35 "from") (strip source ["#ffffff" "#b5b5b5" "#222222"] x0 26 cell)
          (label 0 51 "child") (strip kid organism-colors x0 42 cell))
     [:div {:style (assoc row-style :margin-top ".6rem")}
      (captioned (str "A, lifetime " (:fit a)) (organism-image (:rule a) (:fit a) 220))
      (captioned (str "B, lifetime " (:fit b)) (organism-image (:rule b) (:fit b) 220))
      (captioned (str "child, lifetime " l) (organism-image kid l 220))]]))

;; ## The measure
;;
;; Every scheme is applied to every ordered pair of parents: 552 crosses per
;; scheme, 2.38 million in all. Each child is grown and its lifetime compared
;; with both parents:

^:kindly/hide-code
(def outcome-names
  {:above "outlives both parents" :equal-best "as long as the better parent"
   :between "between the parents" :below "shorter than both" :immortal "never dies (fitness 0)"})

^:kindly/hide-code
(def outcome-colors
  {:above "#c2410c" :equal-best "#f4a340" :between "#fde0b2" :below "#d9d9d9" :immortal "#7a7a7a"})

^:kindly/hide-code
(defn outcome-bar [shares x y w h]
  (into [:g]
        (first
         (reduce (fn [[out x0] o]
                   (let [dx (* w (double (shares o)))]
                     [(conj out (rect x0 y dx h (outcome-colors o))) (+ x0 dx)]))
                 [[] x] rs/outcomes))))

^:kindly/hide-code
(def stats
  "Per scheme: :gain, :kept, :immortal, :changed."
  (into {} (map (juxt :scheme identity)) (rs/scheme-table result)))

^:kindly/hide-code
(def family-rows
  "Per family [[scheme row gain] ...], by gain rate, ties by kept rate."
  (into {} (for [family [:cut :dominance :usage]]
             [family (vec (sort-by (fn [[s _ g]] [(- (double g)) (- (double (:kept (stats s))))])
                                   (rs/family-rows result family)))])))

^:kindly/hide-code
(def baseline
  {:uniform (rs/row-gain result (:uniform result))
   :mutation (rs/mutation-gain result)})

;; Two scores per scheme. The **gain rate** is the share of the 552 crosses
;; whose child outlives *both* parents. Being as good as the better parent does
;; not count, since cloning achieves that. The **kept rate** is the share whose
;; child dies and lives at least as long as the recipient A: the children that
;; A's lineage would keep under Wolfram's acceptance rule. Two baselines sit next to the
;; schemes. Uniform crossover takes every case from A or B by coin flip (32
;; children per pair). Point mutation is one mutation of the better parent of
;; the pair (2,000 mutants per parent), which is what Wolfram's procedure would
;; spend the same attempt on.
;;
;; All outcomes, pooled over each family:

^:kindly/hide-code
(kind/hiccup
 (let [entries (concat (for [family [:cut :dominance :usage]]
                         [(str "all " (count (family-rows family)) " " (name family) " schemes")
                          (rs/outcome-shares result (map second (family-rows family)))])
                       [["uniform crossover" (rs/outcome-shares result (:uniform result))]])
       w 420 x0 190]
   (svg (+ x0 w 10) (+ 34 (* 22 (count entries)))
        (for [[i [text shares]] (map-indexed vector entries)]
          [:g (label 0 (+ 13 (* i 22)) text {:font-size 11})
           (outcome-bar shares x0 (+ 2 (* i 22)) w 15)])
        (for [[i o] (map-indexed vector rs/outcomes)]
          [:g (rect (+ 0 (* i 124)) (+ 12 (* 22 (count entries))) 9 9 (outcome-colors o))
           (label (+ 13 (* i 124)) (+ 20 (* 22 (count entries))) (outcome-names o) {:font-size 8.5})]))))

;; ## All the schemes, ranked
;;
;; Each family sorted by gain rate, best first. The horizontal lines are the two
;; baselines.

^:kindly/hide-code
(kind/hiccup
 (let [w 640 h 300 ml 48 mb 30 mt 10 mr 150
        pw (- w ml mr) ph (- h mt mb)
        top (* 1.1 (apply max (:mutation baseline) (:uniform baseline)
                          (map #(nth (first %) 2) (vals family-rows))))
        y (fn [v] (+ mt (* ph (- 1.0 (/ (double v) top)))))
        curve (fn [family]
                (let [gains (mapv #(nth % 2) (family-rows family))
                      n (count gains)
                      x (fn [i] (+ ml (* pw (/ (double i) n))))]
                  [:g
                   [:path {:d (str "M" ml "," (y 0) " "
                                   (str/join " " (map-indexed (fn [i g] (str "L" (x i) "," (y g) " L" (x (inc i)) "," (y g))) gains))
                                   " L" (+ ml pw) "," (y 0) " Z")
                           :fill (series-colors family) :fill-opacity 0.18
                           :stroke (series-colors family) :stroke-width 1.2}]]))]
   (svg w h
        [:rect {:x ml :y mt :width pw :height ph :fill "none" :stroke frame :stroke-width 0.6}]
        (for [t (range 0 (inc top) (/ top 4.4))]
          [:g [:line {:x1 (- ml 3) :x2 ml :y1 (y t) :y2 (y t) :stroke frame :stroke-width 0.6}]
           (label (- ml 6) (+ 3 (y t)) (percent t) {:text-anchor "end" :font-size 9})])
        (map curve [:cut :dominance :usage])
        (for [[b text] [[:uniform "uniform crossover"] [:mutation "point mutation"]]]
          [:g [:line {:x1 ml :x2 (+ ml pw) :y1 (y (baseline b)) :y2 (y (baseline b))
                      :stroke (series-colors b) :stroke-width 1 :stroke-dasharray "4 3"}]
           (label (+ ml pw 6) (+ 3 (y (baseline b))) (str text " " (percent (baseline b)))
                  {:fill (series-colors b) :font-size 9.5})])
        (for [[i family] (map-indexed vector [:cut :dominance :usage])]
          [:g (rect (+ ml pw 6) (+ mt 4 (* i 15)) 9 9 (series-colors family))
           (label (+ ml pw 19) (+ mt 12 (* i 15)) (str (name family) " (" (count (family-rows family)) ")") {:font-size 9.5})])
        (label (+ ml (/ pw 2)) (- h 8) "schemes of a family, best to worst (each family stretched to full width)"
               {:text-anchor "middle" :font-size 9.5})
        (label 12 (+ mt (/ ph 2)) "gain rate" {:text-anchor "middle" :font-size 9.5
                                              :transform (str "rotate(-90 12 " (+ mt (/ ph 2)) ")")}))))

(kind/table
 (concat
  (for [family [:cut :dominance :usage]
        :let [rows (family-rows family) gains (map #(nth % 2) rows)]]
    {:family (name family) :schemes (count rows)
     :with-any-gain (count (filter pos? gains))
     :best (percent (first gains)) :median (percent (rs/quantile gains 0.5))
     :mean (percent (rs/mean gains))})
  [{:family "uniform crossover" :mean (percent (:uniform baseline))}
   {:family "point mutation of the better parent" :mean (percent (:mutation baseline))}]))

;; ## How much can a child take from B?
;;
;; Every scheme as one point: across, the mean number of cases in which the
;; child differs from A; up, the kept rate. A scheme at the top left changes
;; almost nothing and breaks almost nothing. Blue rings mark the schemes with at
;; least one child that outlives both parents.

^:kindly/hide-code
(kind/hiccup
 (let [w 680 h 380 ml 48 mb 34 mt 10 mr 120 pw (- w ml mr) ph (- h mt mb)
       xmax (* 1.03 (apply max (map :changed (vals stats))))
       x (fn [v] (+ ml (* pw (/ (double v) xmax))))
       y (fn [v] (+ mt (* ph (- 1.0 (double v)))))]
   (svg w h
        [:rect {:x ml :y mt :width pw :height ph :fill "none" :stroke frame :stroke-width 0.6}]
        (for [t [0 0.25 0.5 0.75 1.0]]
          [:g [:line {:x1 (- ml 3) :x2 ml :y1 (y t) :y2 (y t) :stroke frame :stroke-width 0.6}]
           (label (- ml 6) (+ 3 (y t)) (percent t) {:text-anchor "end" :font-size 9})])
        (for [t (range 0 xmax 10)]
          (label (x t) (- h 20) (str t) {:text-anchor "middle" :font-size 9}))
        (for [family [:cut :dominance :usage]
              [scheme _ g] (family-rows family)
              :let [{:keys [changed kept]} (stats scheme)]]
          [:circle {:cx (x changed) :cy (y kept) :r 1.8 :fill (series-colors family) :fill-opacity 0.55}])
        (for [family [:cut :dominance :usage]
              [scheme _ g] (family-rows family)
              :when (pos? g)
              :let [{:keys [changed kept]} (stats scheme)]]
          [:circle {:cx (x changed) :cy (y kept) :r 3.4 :fill "none" :stroke "#1d4ed8" :stroke-width 0.8}])
        (for [[i family] (map-indexed vector [:cut :dominance :usage])]
          [:g [:circle {:cx (+ ml pw 12) :cy (+ mt 9 (* i 15)) :r 3.5 :fill (series-colors family)}]
           (label (+ ml pw 20) (+ mt 12 (* i 15)) (name family) {:font-size 9.5})])
        (label (+ ml (/ pw 2)) (- h 4) "mean number of cases changed in A (of 74)" {:text-anchor "middle" :font-size 9.5})
        (label 12 (+ mt (/ ph 2)) "kept rate" {:text-anchor "middle" :font-size 9.5
                                              :transform (str "rotate(-90 12 " (+ mt (/ ph 2)) ")")}))))

;; ## The usage family: all 512
;;
;; Every usage scheme as its 3 × 3 icon, sorted by gain rate and then kept rate
;; from top left, reading along the rows. In an icon, the row is how A uses a case (never, late,
;; early, top to bottom) and the column how B uses it (left to right). A black
;; cell means the child takes B's outcome there. The color behind each icon is
;; the scheme's kept rate, from white (0%) to dark red (100%). A blue dot marks
;; the schemes with at least one child that outlives both parents.

^:kindly/hide-code
(def top-gain (apply max (map #(nth (first %) 2) (vals family-rows))))

^:kindly/hide-code
(kind/hiccup
 (let [cell 5 pad 3 pitch (+ (* 3 cell) (* 2 pad) 2) cols 32
       rows (family-rows :usage)]
   (svg (* cols pitch) (* (Math/ceil (/ (count rows) (double cols))) pitch)
        (for [[n [[_ id] _ g]] (map-indexed vector rows)
              :let [x (* pitch (mod n cols)) y (* pitch (quot n cols))]]
          [:g (rect x y (- pitch 2) (- pitch 2) (heat (:kept (stats [:usage id]))))
           (usage-icon id (+ x pad) (+ y pad) cell)
           (when (pos? g) [:circle {:cx (+ x pitch -5) :cy (+ y 3) :r 2 :fill "#1d4ed8"}])]))))

^:kindly/hide-code
(defn usage-rule-text [id]
  (let [names ["never" "late" "early"]
        taken (for [ua (range 3) ub (range 3) :when (bit-test (long id) (rc/usage-bit ua ub))]
                (str (names ua) "/" (names ub)))]
    (if (seq taken) (str/join ", " taken) "nothing (clone of A)")))

;; The ten best. "Takes B's outcome where" lists the combinations as A's use /
;; B's use:

^:kindly/hide-code
(kind/table
 (for [[[_ id :as s] row g] (take 10 (family-rows :usage))]
   {:scheme (scheme-name s)
    :takes-Bs-outcome-where (usage-rule-text id)
    :gain (percent g)
    :gains-of-552 (Math/round (* 552.0 (double g)))
    :kept (percent (:kept (stats s)))
    :never-dies (percent (rs/share #{:immortal} (rs/outcome-row result row)))}))

;; Which of the nine combinations matter? For each one, the mean gain rate of
;; the 256 schemes that take B's outcome there, against the 256 that keep A's:

^:kindly/hide-code
(def usage-cell-effect
  (into {} (for [ua (range 3) ub (range 3)
                 :let [bit (rc/usage-bit ua ub)
                       split (group-by (fn [[[_ id]]] (bit-test (long id) bit)) (family-rows :usage))]]
             [[ua ub] {:b (rs/mean (map #(nth % 2) (split true)))
                       :a (rs/mean (map #(nth % 2) (split false)))}])))

^:kindly/hide-code
(kind/hiccup
 (let [cell 62 x0 110 y0 40
       top (apply max (mapcat (juxt :a :b) (vals usage-cell-effect)))
       names ["never" "late" "early"]]
   (svg (+ x0 (* 3 cell) 20) (+ y0 (* 3 cell) 16)
        (label (+ x0 (* 1.5 cell)) 12 "B uses the case" {:text-anchor "middle" :font-size 11})
        (label 0 (+ y0 (* 1.5 cell)) "A uses the case" {:font-size 11})
        (for [i (range 3)]
          [:g (label (+ x0 (* (+ i 0.5) cell)) 30 (names i) {:text-anchor "middle"})
           (label (- x0 6) (+ y0 4 (* (+ i 0.5) cell)) (names i) {:text-anchor "end"})])
        (for [ua (range 3) ub (range 3)
              :let [{:keys [a b]} (usage-cell-effect [ua ub])
                    x (+ x0 (* ub cell)) y (+ y0 (* ua cell))]]
          [:g
           (rect x y (/ cell 2) cell (heat (scaled a top)) frame)
           (rect (+ x (/ cell 2)) y (/ cell 2) cell (heat (scaled b top)) frame)
           (label (+ x (/ cell 4)) (+ y (/ cell 2) -4) "A" {:text-anchor "middle" :font-size 8})
           (label (+ x (/ cell 4)) (+ y (/ cell 2) 8) (percent a) {:text-anchor "middle" :font-size 8.5})
           (label (+ x (* 0.75 cell)) (+ y (/ cell 2) -4) "B" {:text-anchor "middle" :font-size 8})
           (label (+ x (* 0.75 cell)) (+ y (/ cell 2) 8) (percent b) {:text-anchor "middle" :font-size 8.5})]))))

;; ### Symbiogenesis is exactly neutral
;;
;; The schemes that touch only the top row of the icon, the cases A never uses,
;; all give a child with exactly A's lifetime, in every one of the 552 crosses:

(rs/neutral-usage-schemes result)

;; That has to be so. A case that never fires while A develops cannot change A's
;; pattern, whatever outcome is written into it. The merge the overview proposed,
;; "A's outcomes on A's cases and B's on B's", is scheme 6, one of these. The
;; child carries B's developmental program in its genome, but from a single cell
;; it grows as A, and B's program is never run.

^:kindly/hide-code
(kind/table
 [(into {:scheme "usage 6 (merge)"}
        (for [[o v] (rs/outcome-shares result [(nth (:lifetimes result) (.indexOf ^java.util.List (:schemes result) rc/merge-scheme))])]
          [(outcome-names o) (percent v)]))])

;; How much room is there for B's program at all? The number of cases each
;; parent's development uses, out of 74:

^:kindly/hide-code
(kind/table
 (for [family (partition-by :family parents)]
   {:family (inc (:family (first family)))
    :lifetimes (str/join ", " (map :fit family))
    :cases-used (str/join ", " (map #(count (remove zero? (:usage %))) family))}))

;; All 128 usage schemes with a gain have exactly one, and it is the same cross
;; every time: two siblings of the one family that never got going, with
;; lifetimes 1 and 3. The usage family reads development, and that reading
;; finds nothing a blind cut does not find. What it does achieve is safety: the
;; top left of the array above is full of schemes that keep most children
;; viable, because they leave the cases A uses early alone.
;;
;; The best usage scheme at work, on the pair where it gains most. The "from"
;; row marks the cases where the parents differ: grey = kept from A, black =
;; taken from B.

^:kindly/hide-code
(kind/hiccup (cross-figure (:usage (:best result))))

;; ## The cut family: all 2,775
;;
;; Every cut [i, j) as one cell of a triangle: i down, j across. The diagonal
;; holds the shortest cuts, a single case taken from B. The top right corner is
;; the whole genome taken from B. The color is the kept rate; a blue dot marks a
;; cut with at least one child that outlives both parents.

^:kindly/hide-code
(kind/hiccup
 (let [cell 6 x0 30 y0 14
       cut-gain (into {} (for [[[_ i j :as s] _ _] (family-rows :cut)] [[i j] (:kept (stats s))]))
       top 1.0]
   (svg (+ x0 (* (inc rc/n) cell) 110) (+ y0 (* rc/n cell) 20)
        (for [[[i j] g] cut-gain]
          (rect (+ x0 (* j cell)) (+ y0 (* i cell)) cell cell (heat (scaled g top))))
        (for [[[_ i j] _ g] (family-rows :cut) :when (pos? g)]
          [:circle {:cx (+ x0 (* j cell) (/ cell 2)) :cy (+ y0 (* i cell) (/ cell 2)) :r 1.6 :fill "#1d4ed8"}])
        [:rect {:x (+ x0 cell) :y y0 :width (* rc/n cell) :height (* rc/n cell) :fill "none" :stroke frame :stroke-width 0.6}]
        (label (+ x0 (* 38 cell)) 9 "j: end of B's stretch" {:text-anchor "middle"})
        (label 10 (+ y0 (* 37 cell)) "i: start" {:text-anchor "middle" :transform (str "rotate(-90 10 " (+ y0 (* 37 cell)) ")")})
        (for [[n v] (map-indexed vector [0 0.25 0.5 0.75 1.0])]
          [:g (rect (+ x0 (* (inc rc/n) cell) 20) (+ y0 (* n 16)) 12 12 (heat v) frame)
           (label (+ x0 (* (inc rc/n) cell) 38) (+ y0 10 (* n 16)) (percent (* v top)))]))))

;; Kept rate against the length of the stretch taken from B (mean over all cuts
;; of that length):

^:kindly/hide-code
(def gain-by-length
  (->> (family-rows :cut)
       (group-by (fn [[[_ i j]]] (- j i)))
       (map (fn [[len rows]] [len (rs/mean (map #(:kept (stats (first %))) rows))]))
       (sort-by first)
       vec))

^:kindly/hide-code
(kind/hiccup
 (let [w 640 h 200 ml 48 mb 28 mt 8 pw (- w ml 12) ph (- h mt mb)
       top (* 1.1 (apply max (map second gain-by-length)))
       x (fn [len] (+ ml (* pw (/ (double (dec len)) rc/n))))
       y (fn [v] (+ mt (* ph (- 1.0 (/ (double v) top)))))]
   (svg w h
        [:rect {:x ml :y mt :width pw :height ph :fill "none" :stroke frame :stroke-width 0.6}]
        (for [[len g] gain-by-length]
          (rect (x len) (y g) (- (/ pw rc/n) 1) (- (y 0) (y g)) (series-colors :cut)))
        (for [t [0 (/ top 2.2) (/ top 1.1)]]
          (label (- ml 6) (+ 3 (y t)) (percent t) {:text-anchor "end" :font-size 9}))
        (for [len [1 10 20 30 40 50 60 74]]
          (label (+ (x len) (/ pw rc/n 2)) (- h 14) (str len) {:text-anchor "middle" :font-size 9}))
        (label (+ ml (/ pw 2)) (- h 2) "cases taken from B" {:text-anchor "middle" :font-size 9.5}))))

^:kindly/hide-code
(kind/table
 (for [[[_ i j :as s] row g] (take 10 (family-rows :cut))]
   {:scheme (scheme-name s) :cases-from-B (- j i)
    :gain (percent g)
    :gains-of-552 (Math/round (* 552.0 (double g)))
    :kept (percent (:kept (stats s)))
    :never-dies (percent (rs/share #{:immortal} (rs/outcome-row result row)))}))

^:kindly/hide-code
(kind/hiccup (cross-figure (:cut (:best result))))

;; Where the cut family's gains happen. One event is one cut giving a child that
;; outlives both parents in one cross:

^:kindly/hide-code
(def cut-gain-crosses (rs/gain-crosses result :cut))

^:kindly/hide-code
(kind/md
 (let [total (reduce + (map :events cut-gain-crosses))
       weak (reduce + (map :events (filter #(< (long (:donor %)) 100) cut-gain-crosses)))
       siblings (reduce + (map :events (filter :siblings? cut-gain-crosses)))]
   (format "There are %d events in %d different crosses, out of 552. In %d of the events (%s) the donor has a lifetime below 100. %d events are between siblings."
           total (count cut-gain-crosses) weak (percent (/ (double weak) total)) siblings)))

^:kindly/hide-code
(kind/table
 (for [{:keys [recipient donor siblings? events]} (take 12 cut-gain-crosses)]
   {:recipient-lifetime recipient :donor-lifetime donor
    :relation (if siblings? "siblings" "strangers") :events events}))

;; A donor that lives for one step is close to the null rule: most of its
;; outcomes are the background color or leftovers of neutral drift. Taking a
;; short stretch from it rewrites two or three cases of the recipient at once.
;; Wolfram reports that several mutations per step can do better than one
;; ([2025, appendix](https://writings.stephenwolfram.com/2025/11/whats-special-about-life-bulk-orchestration-and-the-rulial-ensemble-in-biology-and-beyond/#appendix-different-adaptive-strategies)),
;; and part 2 found the same. The best cuts look like that effect, not like two
;; developmental programs being combined.

;; ## The dominance family: all 1,024
;;
;; Every dominance scheme as its 5 × 5 icon, sorted by gain rate and then kept
;; rate from top left. Cell (p, q) of an icon has the color the child gets when
;; the parents say p and q. White is the background color 0. Behind each icon,
;; the kept rate; a blue dot marks a scheme with at least one gain.

^:kindly/hide-code
(kind/hiccup
 (let [cell 3 pad 2 pitch (+ (* 5 cell) (* 2 pad) 1) cols 40
       rows (family-rows :dominance)]
   (svg (* cols pitch) (* (Math/ceil (/ (count rows) (double cols))) pitch)
        (for [[n [[_ id] _ g]] (map-indexed vector rows)
              :let [x (* pitch (mod n cols)) y (* pitch (quot n cols))]]
          [:g (rect x y (- pitch 1) (- pitch 1) (heat (:kept (stats [:dominance id]))))
           (dominance-icon id (+ x pad) (+ y pad) cell)
           (when (pos? g) [:circle {:cx (+ x pitch -4) :cy (+ y 3) :r 2 :fill "#1d4ed8"}])]))))

;; For each pair of colors, the mean gain rate of the 512 schemes in which the
;; one or the other wins:

^:kindly/hide-code
(kind/table
 (for [[[p q] bit] (sort-by val rc/color-pair-index)
       :let [split (group-by (fn [[[_ id]]] (bit-test (long id) (long bit))) (family-rows :dominance))
             color-name ["white (0)" "yellow (1)" "red (2)" "blue (3)" "green (4)"]]]
   {:pair (str (color-name p) " vs " (color-name q))
    (keyword "first-wins") (percent (rs/mean (map #(nth % 2) (split false))))
    (keyword "second-wins") (percent (rs/mean (map #(nth % 2) (split true))))}))

^:kindly/hide-code
(kind/table
 (for [[s row g] (take 10 (family-rows :dominance))]
   {:scheme (scheme-name s)
    :gain (percent g)
    :gains-of-552 (Math/round (* 552.0 (double g)))
    :kept (percent (:kept (stats s)))
    :never-dies (percent (rs/share #{:immortal} (rs/outcome-row result row)))}))

^:kindly/hide-code
(kind/hiccup (cross-figure (:dominance (:best result))))

;; ## Who can cross with whom
;;
;; The 24 × 24 table of crosses, recipient A down, donor B across, parents in
;; family order, so the 3 × 3 blocks on the diagonal are the sibling crosses.
;; Each cell is the kept rate of that one cross over all schemes of a family:
;; how often the child dies and lives at least as long as A.

^:kindly/hide-code
(defn pair-matrix [family]
  (let [rows (map second (family-rows family))
        pair-gain (vec (for [p (range (count pairs))
                             :let [[i j] (nth pairs p)]]
                         (rs/share #(>= (long %) (rs/fit result i)) (map #(nth % p) rows))))]
    (zipmap pairs pair-gain)))

^:kindly/hide-code
(kind/hiccup
 (let [cell 9 n (count parents) gap 40
       matrices (mapv pair-matrix [:cut :dominance :usage])
       top (apply max (mapcat vals matrices))
       side (* n cell)]
   [:div
    (svg (+ (* 3 side) (* 2 gap)) (+ side 22)
         (for [[m [family matrix]] (map-indexed vector (map vector [:cut :dominance :usage] matrices))
               :let [x0 (* m (+ side gap))]]
           [:g
            (label (+ x0 (/ side 2)) 10 (name family) {:text-anchor "middle" :font-size 11})
            (for [[[i j] g] matrix]
              (rect (+ x0 (* j cell)) (+ 16 (* i cell)) cell cell (heat (scaled g top))))
            (for [f (range 0 (inc n) 3)]
              [:g [:line {:x1 (+ x0 (* f cell)) :x2 (+ x0 (* f cell)) :y1 16 :y2 (+ 16 side) :stroke frame :stroke-width 0.5}]
               [:line {:x1 x0 :x2 (+ x0 side) :y1 (+ 16 (* f cell)) :y2 (+ 16 (* f cell)) :stroke frame :stroke-width 0.5}]])]))
    [:p {:style {:font-size ".8rem" :color "#666"}} (str "Darkest cell: " (percent top) " of the family's schemes give a child that A would keep.")]]))

;; Siblings against strangers, mean gain rate. Most sibling pairs are identical
;; genomes (see the parents), so their children are copies and the sibling
;; columns are close to trivial. Relatives that really differ come in the
;; section on all children of a pair.

^:kindly/hide-code
(kind/table
 (concat
  (for [family [:cut :dominance :usage]
        :let [rows (map second (family-rows family))]]
    {:scheme (str "all " (name family) " schemes")
     :gain-siblings (percent (rs/mean (map #(rs/gain result % related) rows)))
     :gain-strangers (percent (rs/mean (map #(rs/gain result % unrelated) rows)))
     :never-dies-siblings (percent (rs/mean (map #(rs/share #{:immortal} (map (rs/outcome-row result %) related)) rows)))
     :never-dies-strangers (percent (rs/mean (map #(rs/share #{:immortal} (map (rs/outcome-row result %) unrelated)) rows)))})
  [(let [rows (:uniform result)]
     {:scheme "uniform crossover"
      :gain-siblings (percent (rs/mean (map #(rs/gain result % related) rows)))
      :gain-strangers (percent (rs/mean (map #(rs/gain result % unrelated) rows)))
      :never-dies-siblings (percent (rs/mean (map #(rs/share #{:immortal} (map (rs/outcome-row result %) related)) rows)))
      :never-dies-strangers (percent (rs/mean (map #(rs/share #{:immortal} (map (rs/outcome-row result %) unrelated)) rows)))})]))

;; ## Control: does the best scheme read anything?
;;
;; A scheme could score well only because it takes the right *number* of cases
;; from B. The control keeps that number and moves the cases: for every cross, as
;; many of B's differing outcomes as the scheme took, at random differing cases
;; (16 draws per cross).

^:kindly/hide-code
(kind/table
 (for [[family scheme] (:best result)
       :let [[_ row g] (first (family-rows family))]]
   {:family (name family) :best-scheme (scheme-name scheme)
    :gain (percent g)
    :same-number-at-random-cases (percent (rs/row-gain result (get (:shuffle-control result) scheme)))
    :mean-cases-changed-in-A (format "%.1f" (rs/changed-cases result scheme))}))

;; ## All children of a pair
;;
;; The three families are a sample of schemes. For close relatives the sample
;; can be replaced by the whole. If A and B differ in d cases, a child that
;; copies every case from one of them is one of 2^d genomes. Every scheme of the
;; kind studied here, deterministic or random, picks one of them. For d up to
;; 14 all of them can be grown.
;;
;; The relatives are made for the purpose, since the siblings above mostly did
;; not diverge. A founder climbs for 300 attempts. Two branches climb on
;; separately until each differs from the founder in up to 7 cases. A
;; difference in a case the branch never uses is reverted first, which cannot
;; change its pattern, so every difference left sits in a case that fires. 24
;; such pairs of cousins:

^:kindly/hide-code
(def cousins (vec (rs/tabled complete)))

^:kindly/hide-code
(kind/table
 {:column-names ["pair" "founder" "A" "B" "A's changes" "B's changes" "differing cases"
                 "children" "outlive both" "never die" "best child"]
  :row-vectors
  (for [{:keys [family founder a b from-a from-b d children gains best shares]} (map rs/pair-stats (:cousins complete))]
    [(inc family) founder a b from-a from-b d
     (if (pos? children) children "identical")
     (if shares (str gains " (" (percent (:above shares)) ")") "")
     (if shares (percent (:immortal shares)) "")
     (or best "")])})

^:kindly/hide-code
(defn png-uri
  "A w x h image from a function (x, y) -> 0xRRGGBB, as a data URI."
  [w h rgb]
  (let [image (BufferedImage. w h BufferedImage/TYPE_INT_RGB)
        out (ByteArrayOutputStream.)]
    (doseq [y (range h) x (range w)] (.setRGB image x y (int (rgb x y))))
    (ImageIO/write image "png" out)
    (str "data:image/png;base64," (.encodeToString (Base64/getEncoder) (.toByteArray out)))))

^:kindly/hide-code
(defn subsets-by-size
  "All subsets of the given bit positions as masks, fewest bits first."
  [bits]
  (->> (range (bit-shift-left 1 (count bits)))
       (map (fn [n] (reduce (fn [mask [i bit]] (if (bit-test (long n) (long i)) (bit-or (long mask) (bit-shift-left 1 (long bit))) mask))
                            0 (map-indexed vector bits))))
       (sort-by #(Long/bitCount (long %)))
       vec))

^:kindly/hide-code
(defn pair-table-figure
  "Every child of one pair as one pixel. Down: which of A's own changes are
  given up (none in the top row). Across: which of B's changes are taken (none
  in the left column). Top left is A, bottom right is B."
  [{:keys [founder a b diff lifetimes family]}]
  (let [a-changed? (fn [case] (not= (nth (:rule a) case) (nth (:rule founder) case)))
        row-bits (vec (keep-indexed (fn [t case] (when (a-changed? case) t)) diff))
        col-bits (vec (keep-indexed (fn [t case] (when-not (a-changed? case) t)) diff))
        rows (subsets-by-size row-bits)
        cols (subsets-by-size col-bits)
        la (long (:fit a)) lb (long (:fit b))
        color (fn [x y]
                (Integer/parseInt
                 (subs (outcome-colors (rs/outcome la lb (nth lifetimes (bit-or (long (nth rows y)) (long (nth cols x)))))) 1)
                 16))
        scale (max 1 (quot 150 (max (count rows) (count cols))))]
    (captioned (str "pair " (inc family) ": A " la ", B " lb)
               [:img {:src (png-uri (count cols) (count rows) color)
                      :style {:width (str (max 14 (* scale (count cols))) "px") :height (str (max 14 (* scale (count rows))) "px")
                              :image-rendering "pixelated" :border (str "0.5px solid " frame) :display "block"}}])))

;; Every child of every listed pair, one pixel each. Down, which of A's own
;; changes the child gives up: none in the top row, all in the bottom row.
;; Across, which of B's changes it takes: none on the left, all on the right.
;; So the top left pixel is A, the bottom right is B, the bottom left is close
;; to the founder, and the top right is the child with the changes of both
;; branches. A table is a thin strip when one branch has few changes of its
;; own. Colors as before:

^:kindly/hide-code
(kind/hiccup
 [:div
  (into [:div {:style (assoc row-style :align-items "flex-start")}] (map pair-table-figure cousins))
  (svg 640 16
       (for [[i o] (map-indexed vector rs/outcomes)]
         [:g (rect (* i 126) 3 9 9 (outcome-colors o))
          (label (+ 13 (* i 126)) 11 (outcome-names o) {:font-size 8.5})]))])

;; All children pooled, every pair weighted equally, next to the crosses of the
;; first part:

^:kindly/hide-code
(kind/hiccup
 (let [entries [["all children of cousin pairs" (rs/pooled-shares complete)]
                ["uniform crossover, 24 first parents" (rs/outcome-shares result (:uniform result))]]
       w 420 x0 220]
   (svg (+ x0 w 10) (* 22 (count entries))
        (for [[i [text shares]] (map-indexed vector entries)]
          [:g (label 0 (+ 13 (* i 22)) text {:font-size 11})
           (outcome-bar shares x0 (+ 2 (* i 22)) w 15)]))))

;; Does it matter how much the child takes from the other parent? The share of
;; children that outlive both parents, and the share that never die, against the
;; share of the differing cases taken from the other parent:

^:kindly/hide-code
(kind/table
 (for [{:keys [bin gain immortal]} (rs/donor-share-curve complete 5)]
   {:share-taken-from-B (str (* 20 bin) "–" (* 20 (inc bin)) "%")
    :outlive-both (percent gain) :never-die (percent immortal)}))

;; The tables are mostly grey: more than half of all children never die, also
;; between cousins a few accepted mutations apart. The dark red pixels, children
;; that outlive both parents, exist in half of the pairs. They are common where
;; the parents are young and short-lived, and rare where both parents already
;; live for hundreds of steps.

;; ## All small programs
;;
;; With the complete tables in hand, a scheme is just a way of pointing at one
;; pixel per pair. The question becomes whether a simple program points at good
;; pixels more often than a random choice does.
;;
;; A program here is a finite-state machine that walks the differing cases in
;; genome order. At each one it reads a symbol, writes A or B, the parent whose
;; outcome the child takes, and moves to its next state. Two alphabets:
;;
;; - **blind**: one symbol, "here is a difference". A blind machine writes a
;;   fixed, eventually periodic sequence of A's and B's. All machines with 1 to 5
;;   states: 2, 16, 216, 4,096 and 100,000.
;; - **reads usage**: four symbols, whether the recipient uses the case within
;;   its first 30 steps and whether the donor does. All machines with 1 and 2
;;   states: 16 and 65,536.
;;
;; Every machine runs on every cousin cross, each pair in both directions, 44
;; crosses. No organism is grown for this: the child is looked up in the tables.
;; The cut, dominance and usage schemes of the first part are scored the same
;; way. "Best on one half, scored on the other" picks the best program on the
;; pairs with even number and reports its gain rate on the odd ones, then the
;; reverse.

^:kindly/hide-code
(def chance (rs/chance complete))

^:kindly/hide-code
(def class-names
  (array-map [:blind 1] "blind, 1 state" [:blind 2] "blind, 2 states" [:blind 3] "blind, 3 states"
             [:blind 4] "blind, 4 states" [:blind 5] "blind, 5 states"
             [:usage 1] "reads usage, 1 state" [:usage 2] "reads usage, 2 states"))

^:kindly/hide-code
(def classes
  (concat (for [[k text] class-names :when (get (:machine-scores complete) k)]
            [text (rs/class-stats complete (get (:machine-scores complete) k))])
          (for [[family rows] (rs/scheme-family-scores complete)]
            [(str "all " (name family) " schemes of the first part") (rs/class-stats complete (map second rows))])))

(kind/table
 (concat
  (for [[text {:keys [schemes mean-gain best-gain mean-kept picked-on-even picked-on-odd]}] classes]
    {:class text :programs schemes
     :mean-gain (percent mean-gain) :best-gain (percent best-gain)
     :best-on-one-half-scored-on-the-other (str (percent (:test picked-on-even)) " and " (percent (:test picked-on-odd)))
     :mean-kept (percent mean-kept)})
  [{:class "a random mask (chance)" :mean-gain (percent (:gain chance)) :mean-kept (percent (:kept chance))}]))

;; The gain rate of every program of a class, sorted, with chance as the dashed
;; line:

^:kindly/hide-code
(kind/hiccup
 (let [w 680 h 300 ml 48 mb 30 mt 10 mr 190 pw (- w ml mr) ph (- h mt mb)
       total (let [{:keys [even odd]} (rs/cross-counts complete)] (+ even odd))
       curves (for [[k text] class-names
                    :let [scores (get (:machine-scores complete) k)]
                    :when (and scores (> (count scores) 2))]
                [text (vec (sort > (map (fn [[g0 g1]] (/ (double (+ (long g0) (long g1))) total)) scores)))])
       top (* 1.1 (max (:gain chance) (apply max 0.001 (mapcat second curves))))
       y (fn [v] (+ mt (* ph (- 1.0 (/ (double v) top)))))
       palette ["#5e81b5" "#e19c24" "#8fb032" "#eb6235" "#8778b3" "#c56e1a"]]
   (svg w h
        [:rect {:x ml :y mt :width pw :height ph :fill "none" :stroke frame :stroke-width 0.6}]
        (for [t (range 0 top (/ top 4.4))]
          [:g [:line {:x1 (- ml 3) :x2 ml :y1 (y t) :y2 (y t) :stroke frame :stroke-width 0.6}]
           (label (- ml 6) (+ 3 (y t)) (percent t) {:text-anchor "end" :font-size 9})])
        (for [[i [text gains]] (map-indexed vector curves)
              :let [n (count gains)
                    step (max 1 (quot n 400))
                    points (for [j (range 0 n step)] (str (+ ml (* pw (/ (double j) n))) "," (y (nth gains j))))]]
          [:g [:path {:d (str "M" (str/join " L" points)) :fill "none" :stroke (palette i) :stroke-width 1.4}]
           [:line {:x1 (+ ml pw 8) :x2 (+ ml pw 24) :y1 (+ mt 10 (* i 16)) :y2 (+ mt 10 (* i 16)) :stroke (palette i) :stroke-width 2}]
           (label (+ ml pw 28) (+ mt 13 (* i 16)) (str text " (" n ")") {:font-size 9.5})])
        [:line {:x1 ml :x2 (+ ml pw) :y1 (y (:gain chance)) :y2 (y (:gain chance)) :stroke "#333333" :stroke-width 1 :stroke-dasharray "4 3"}]
        (label (+ ml pw 6) (+ 3 (y (:gain chance))) (str "chance " (percent (:gain chance))) {:font-size 9.5})
        (label (+ ml (/ pw 2)) (- h 6) "programs of a class, best to worst (each class stretched to full width)" {:text-anchor "middle" :font-size 9.5})
        (label 12 (+ mt (/ ph 2)) "gain rate on cousin crosses" {:text-anchor "middle" :font-size 9.5
                                                                :transform (str "rotate(-90 12 " (+ mt (/ ph 2)) ")")}))))

;; The best blind machines, each shown by what it writes along 24 differences
;; in a row (white = A's outcome, black = B's):

^:kindly/hide-code
(kind/hiccup
 (let [total (let [{:keys [even odd]} (rs/cross-counts complete)] (+ even odd))
       ranked (->> (for [[[alphabet states] scores] (:machine-scores complete)
                         :when (= :blind alphabet)
                         [index [g0 g1]] (map-indexed vector scores)]
                     {:states states :index index :gain (/ (double (+ (long g0) (long g1))) total)})
                   (sort-by (juxt (comp - :gain) :states))
                   (map (fn [m] (assoc m :mask (rcc/machine-mask (rcc/machine (:index m) (:states m) 1) 1 (long-array 24)))))
                   (reduce (fn [seen m] (if (some #(= (:mask %) (:mask m)) seen) seen (conj seen m))) [])
                   (take 12))
       cell 9]
   (svg 420 (* 16 (count ranked))
        (for [[i {:keys [states mask gain]}] (map-indexed vector ranked)]
          [:g (strip (map #(if (bit-test (long mask) (long %)) 1 0) (range 24)) ["#ffffff" "#222222"] 0 (* i 16) cell)
           (label (+ 8 (* 24 cell)) (+ 8 (* i 16)) (str states (if (= 1 states) " state, " " states, ") (percent gain)) {:font-size 9.5})]))))

;; No class does better on average than a random mask. The best programs of
;; the larger classes reach two to six times chance, but they are the best of
;; up to 100,000 on 44 crosses. Held to pairs they were not chosen on, they
;; gain in 0 to 3 of about 22 crosses, which is too few to tell from chance.
;; Reading development gives no clear advantage: the usage machines average
;; 1.7% and 2.2%, the blind ones up to 1.8%. The good children exist, and the
;; listed programs do not find them.

;; ## Does it help evolution?
;;
;; The enumeration scores single crosses between finished organisms. The test
;; that matters is inside adaptive evolution. 32 lineages start from the null
;; rule and run for 1,500 attempts, 8 replicates per arm. In the control every
;; attempt is a point mutation, which is Wolfram's procedure. In the other arms
;; one attempt in five is instead a cross with a random other lineage, the
;; lineage itself as recipient A. Acceptance is the same everywhere: keep the
;; result when the lifetime does not drop. Every attempt costs one lifetime
;; evaluation.

^:kindly/hide-code
(def arm-names
  {:mutation "point mutation only (Wolfram)"
   :clone "+ copy of B (selection, no recombination)"
   :uniform "+ uniform crossover"
   :merge "+ merge (usage 6)"
   :best-cut (str "+ best cut (" (scheme-name (:cut (:best result))) ")")
   :best-dominance (str "+ best dominance (" (scheme-name (:dominance (:best result))) ")")
   :best-usage (str "+ best usage (" (scheme-name (:usage (:best result))) ")")})

^:kindly/hide-code
(def arm-colors
  (zipmap rs/arms ["#555555" "#b0b0b0" "#eb6235" "#8778b3" "#5e81b5" "#e19c24" "#8fb032"]))

^:kindly/hide-code
(defn median-series [arm]
  (->> (for [run (rs/arm-runs result arm) s (:trajectory run)] s)
       (group-by :attempt)
       (map (fn [[t snaps]] [t (rs/quantile (mapcat :fits snaps) 0.5)]))
       (sort-by first)
       vec))

;; One more control: in the "copy of B" arm the cross is a plain copy of the
;; other lineage's genome. Kept when it lives at least as long, this is selection
;; between lineages and involves no recombination at all. It shows how much of a
;; cross arm's benefit is just catching up with a better partner.
;;
;; Median lifetime of the 256 lineages of each arm:

^:kindly/hide-code
(kind/hiccup
 (let [w 680 h 320 ml 48 mb 30 mt 10 mr 210 pw (- w ml mr) ph (- h mt mb)
       series (into {} (for [arm rs/arms] [arm (median-series arm)]))
       steps (:steps (:population result))
       top (* 1.05 (apply max (mapcat #(map second %) (vals series))))
       x (fn [t] (+ ml (* pw (/ (double t) steps))))
       y (fn [v] (+ mt (* ph (- 1.0 (/ (double v) top)))))]
   (svg w h
        [:rect {:x ml :y mt :width pw :height ph :fill "none" :stroke frame :stroke-width 0.6}]
        (for [t (range 0 (inc top) (max 1 (* 100 (Math/ceil (/ top 500.0)))))]
          [:g [:line {:x1 (- ml 3) :x2 ml :y1 (y t) :y2 (y t) :stroke frame :stroke-width 0.6}]
           (label (- ml 6) (+ 3 (y t)) (str (long t)) {:text-anchor "end" :font-size 9})])
        (for [t (range 0 (inc steps) 250)]
          (label (x t) (- h 16) (str t) {:text-anchor "middle" :font-size 9}))
        (for [arm rs/arms]
          [:path {:d (str "M" (str/join " L" (map (fn [[t v]] (str (x t) "," (y v))) (series arm))))
                  :fill "none" :stroke (arm-colors arm) :stroke-width 1.6}])
        (for [[i arm] (map-indexed vector rs/arms)]
          [:g [:line {:x1 (+ ml pw 8) :x2 (+ ml pw 24) :y1 (+ mt 10 (* i 16)) :y2 (+ mt 10 (* i 16))
                      :stroke (arm-colors arm) :stroke-width 2}]
           (label (+ ml pw 28) (+ mt 13 (* i 16)) (arm-names arm) {:font-size 9.5})])
        (label (+ ml (/ pw 2)) (- h 3) "attempts per lineage" {:text-anchor "middle" :font-size 9.5}))))

(kind/table
 (for [arm rs/arms :let [fits (rs/arm-finals result arm)]]
   {:arm (arm-names arm)
    :q25 (rs/quantile fits 0.25) :median (rs/quantile fits 0.5) :q75 (rs/quantile fits 0.75)
    :max (apply max fits)
    :replicate-medians (str/join " " (sort (map #(rs/quantile (map :fit (:final %)) 0.5) (rs/arm-runs result arm))))}))

;; Where the improvements came from. A "gain" is an attempt that raised the
;; lineage's lifetime:

(kind/table
 (for [arm rs/arms
       :let [{:keys [sex mutation]} (rs/arm-tally result arm)
             rate (fn [{:keys [tries gains]}] (if (pos? tries) (percent (/ (double gains) tries)) "–"))]]
   {:arm (arm-names arm)
    :crosses (:tries sex) :cross-gains (:gains sex) :gain-per-cross (rate sex)
    :cross-gains-above-both (:above-both sex)
    :mutations (:tries mutation) :mutation-gains (:gains mutation) :gain-per-mutation (rate mutation)}))

;; The longest-lived organism of each arm:

^:kindly/hide-code
(kind/hiccup
 (into [:div {:style row-style}]
       (for [arm rs/arms
             :let [lin (apply max-key :fit (mapcat :final (rs/arm-runs result arm)))]]
         (captioned (str (arm-names arm) ": " (:fit lin)) (organism-image (:rule lin) (:fit lin) 260)))))

;; ## What it shows
;;
;; - **In this model, recombination between evolved organisms does not combine
;;   their abilities.** No scheme in three exhaustively listed families does it
;;   reliably, and the default scheme of genetic algorithms, uniform crossover,
;;   does not do it once. The reason is visible in the parents: an evolved
;;   organism uses every case of its rule, and separately evolved organisms use
;;   the same cases for different purposes. There are no building blocks to
;;   exchange. This is the second of the two outcomes the series overview named:
;;   computational irreducibility blocks the decomposition.
;; - **Hybrid breakdown starts within a few mutations.** Cousins whose genomes
;;   differ in at most 12 cases, every one of them in use, already give children
;;   that never die more often than not. In biology hybrid breakdown between
;;   diverged populations is the standard picture (Dobzhansky 1937, Muller
;;   1942). Here it needs no added mechanism and very little divergence.
;; - **The complete tables say why schemes fail.** Good children are few among
;;   the 2^d, and half of the pairs have none. A scheme is a rule that has to
;;   work across pairs, and no program in the listed classes, reading position,
;;   outcome or usage, lands on them more often than a random mask.
;; - **Symbiogenesis needs a different organism.** A merged rule grown from one
;;   cell is just A. For B's program to run, the merged organism would have to
;;   start from more than one cell, or the fitness would have to reward more than
;;   one pattern. That is a change of the model, not of the scheme.
;; - **What a second lineage is good for is its whole genome.** Copying a
;;   partner that lives at least as long is the strongest single addition, as the
;;   tournament was in part 2. Uniform crossover gets part of the way, and part
;;   of that is real recombination: a third of its successful crosses outlive
;;   both parents. The enumeration found no such child between finished
;;   strangers, so when during a run these crosses succeed is a loose thread.
;; - **Ranking schemes on finished organisms does not predict their use in
;;   evolution.** The enumeration picks schemes for rare jackpots between two
;;   fixed genomes. Evolution needs a scheme whose kept children are still
;;   evolvable. The best cut and the best dominance scheme are kept often
;;   (32,237 and 20,627 kept crosses) and still drag the arm below the control.
;;
;; ## Limits
;;
;; - One set of 24 parents from 8 founders, one seed. Five of the eight families
;;   are three copies of one genome, and one family never left lifetimes 1 to 3.
;; - The cousin pairs are built to be listable: branches stop at 7 changed cases,
;;   so the complete tables cover close relatives only (2 to 12 differing cases,
;;   22 pairs, 2 more turned out identical). Fifteen of the 22 pairs are young,
;;   with lifetimes below 50.
;; - "All small programs" means all machines of two alphabets up to 5 and 2
;;   states, scored on 44 crosses. A larger alphabet, such as the outcomes
;;   themselves, is not listable this way. The machines were not tried inside
;;   evolution.
;; - With at most 9 gains per scheme, the order among the top schemes is mostly
;;   ties and chance. The shuffled control for the best cut (0.03% against 1.6%)
;;   says its position matters for these parents, not that it would for others.
;; - The cut family depends on the order of cases along the genome, which is a
;;   convention.
;; - All schemes copy case by case and are deterministic. Schemes that read the
;;   pattern, or that are themselves evolved as in part 2, are outside the three
;;   families.
;; - In the evolution test one attempt in five is a cross; that share was not
;;   varied. The arms that read usage grow each kept organism once more to
;;   classify its cases, which is not counted as an attempt.
;;
;; ## Loose threads
;;
;; - **Sex within a species.** Run recombination inside a population that shares
;;   ancestry through copying, so that partners are a few mutations apart. The
;;   cousin tables say gains exist there for young organisms.
;; - **When does uniform crossover gain?** In the evolution test 275 of its
;;   crosses outlive both parents. Whether those happen early, between young
;;   lineages, is not recorded.
;; - **The neutral merge as a source of raw material.** Repeat the merge arm with
;;   more replicates and with a control that writes random outcomes into unused
;;   cases instead of a partner's.
;; - **Symbiogenesis with two seeds.** Let the merged organism start from two
;;   cells and ask whether a pair of patterns under one rule outlives either.
;; - **Evolved schemes.** Make the recombination scheme heritable and select it
;;   by what it produces inside evolution, as part 2 did for mutation.
;;
;; ## Runs
;;
;; Code: [`recombination.clj`](https://github.com/benjamin-asdf/ruliobiology/blob/main/src/ruliobiology/recombination.clj).
;; The enumeration of the three families takes about 6 minutes, the complete
;; tables with the machines about 2, and the evolution test about 9, on a
;; 20-thread desktop CPU (Intel Core i5-14600). All runs are seeded.
;; Code for the complete tables and the machines:
;; [`recombination_complete.clj`](https://github.com/benjamin-asdf/ruliobiology/blob/main/src/ruliobiology/recombination_complete.clj).

(:seconds result)

(:evolution-seconds result)

(:complete-seconds complete)

;; ## References
;;
;; - Dobzhansky, T. (1937). *Genetics and the Origin of Species*. Columbia University Press.
;; - Livnat, A., Papadimitriou, C., Dushoff, J. and Feldman, M. W. (2008). A mixability theory for the role of sex in evolution. *PNAS* 105, 19803–19808.
;; - Muller, H. J. (1942). Isolating mechanisms, evolution and temperature. *Biological Symposia* 6, 71–125.
;; - Sagan, L. (1967). On the origin of mitosing cells. *Journal of Theoretical Biology* 14, 225–274.
;; - Watson, R. A. (2006). *Compositional Evolution: The Impact of Sex, Symbiosis, and Modularity on the Gradualist Framework of Evolution*. MIT Press.
;; - Wolfram, S. (2024). [Why Does Biological Evolution Work? A Minimal Model for Biological Evolution and Other Adaptive Processes](https://writings.stephenwolfram.com/2024/05/why-does-biological-evolution-work-a-minimal-model-for-biological-evolution-and-other-adaptive-processes/).
;; - Wolfram, S. (2026). [Games between Programs: The Ruliology of Competition](https://writings.stephenwolfram.com/2026/06/games-between-programs-the-ruliology-of-competition/).
;; - Wolfram, S. (2026). ["Endless Forms Most Beautiful and Most Wonderful": Ruliobiology and the Theoretical Foundations of Biological Form](https://writings.stephenwolfram.com/2026/10/endless-forms-most-beautiful-and-most-wonderful-ruliobiology-and-the-theoretical-foundations-of-biological-form/).
