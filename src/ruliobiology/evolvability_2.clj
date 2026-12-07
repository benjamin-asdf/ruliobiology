(ns ruliobiology.evolvability-2
  "My evolvability angle on ruliobiology, post 2: M as a mutation language.

  Same testbed as post 1 (symmetric 5-color CA rules, fitness = lifetime,
  Wolfram's acceptance: keep a mutant when lifetime does not drop).

  M is a short program, a vector of 1..8 ops, run in order on the rule:
    [:point]          one uniformly random case to a random other color (Wolfram's Mut)
    [:point cls]      the same, restricted to the parent's cases of usage class
                      cls: :unused (never fires), :late (fires only after step 30),
                      :early (fires within the first 30 steps)
    [:copy]           copy the outcome of one random case onto another
    [:swap]           swap the outcomes of two random cases
    [:recolor]        swap two nonzero colors in every outcome
  Meta ops, run on the child's copy of M (autoconstructive arms only):
    [:dup] duplicate a random op   [:del] delete a random op   [:new] replace a random op
  A mutant that equals its parent is not offered to selection.

  Seven arms, each N lineages starting from the null rule and M = [[:point]]:
    :control       fixed M = [[:point]]
    :control-tour  the same, with a tournament between lineages
    :linked        each lineage carries its own M (rule ops + meta ops + background noise)
    :linked-tour   the same, with a tournament between lineages
    :split         a separate population of M's (rule ops only), credited for improvements
    :fixed-late    fixed M = [[:point :late]], the operator the split M's converge on
    :split-tour    :split plus the tournament between lineages
  Tournament: every W attempts the worst quarter of lineages (by lifetime) is
  replaced by copies of the best quarter, M included.

  Final run:  clojure -J-Xmx6g -M:dev -m ruliobiology.evolvability-2 final
  Dev run:    clojure -J-Xmx6g -M:dev -m ruliobiology.evolvability-2 dev"
  (:require [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [ruliobiology.evolvability :as ev])
  (:import (java.util SplittableRandom)))

(set! *warn-on-reflection* true)

;; ## The language

(def rule-ops
  [[:point] [:point :unused] [:point :late] [:point :early] [:copy] [:swap] [:recolor]])

(def meta-ops [[:dup] [:del] [:new]])

(def meta-op? (set meta-ops))

(def max-len 8)

(def wolfram-m [[:point]])

(def late-m [[:point :late]])

(defn rand-nth* [^SplittableRandom rng xs] (nth xs (.nextInt rng (count xs))))

(defn usage-classes
  "Free case indices by usage class, for the parent rule."
  [rule cap]
  (let [{:keys [total early]} (ev/case-usage rule cap ev/early-steps)]
    (group-by (fn [j] (cond (pos? (long (nth early j))) :early
                            (pos? (long (nth total j))) :late
                            :else :unused))
              (range ev/n-free))))

(defn other-color ^long [^SplittableRandom rng ^long old]
  (mod (+ old 1 (.nextInt rng (dec ev/k))) ev/k))

(defn run-rule-op
  "One rule op on the rule. usage is a delay of the parent's usage classes."
  [^SplittableRandom rng rule [op cls] usage]
  (case op
    :point (let [pool (if cls (get @usage cls) (range ev/n-free))
                 pool (if (seq pool) pool (range ev/n-free))
                 j (rand-nth* rng (vec pool))]
             (assoc rule j (other-color rng (nth rule j))))
    :copy (let [i (.nextInt rng ev/n-free) j (.nextInt rng ev/n-free)]
            (assoc rule j (nth rule i)))
    :swap (let [i (.nextInt rng ev/n-free) j (.nextInt rng ev/n-free)]
            (assoc rule i (nth rule j) j (nth rule i)))
    :recolor (let [a (inc (.nextInt rng (dec ev/k)))
                   b (let [b (inc (.nextInt rng (- ev/k 2)))] (if (>= b a) (inc b) b))]
               (mapv #(condp = (long %) a b b a %) rule))))

(defn mutant
  "The rule produced by running M's rule ops on it."
  [^SplittableRandom rng m rule cap]
  (let [usage (delay (usage-classes rule cap))]
    (reduce (fn [r op] (if (meta-op? op) r (run-rule-op rng r op usage))) rule m)))

(defn edit
  "One structural edit of M: replace, insert or delete a random op, drawn from ops."
  [^SplittableRandom rng m ops]
  (let [n (count m)
        i (.nextInt rng n)
        choice (.nextInt rng 3)]
    (cond
      (and (= choice 1) (< n max-len)) (vec (concat (subvec m 0 i) [(rand-nth* rng ops)] (subvec m i)))
      (and (= choice 2) (> n 1)) (vec (concat (subvec m 0 i) (subvec m (inc i))))
      :else (assoc m i (rand-nth* rng ops)))))

(def noise 0.05)

(defn child-m
  "M's copy for the child: M's own meta ops act on it in order, then with
  probability noise one background edit."
  [^SplittableRandom rng m]
  (let [ops (into rule-ops meta-ops)
        m' (reduce (fn [c op]
                     (let [n (count c) i (.nextInt rng n)]
                       (case (first op)
                         :dup (if (< n max-len) (vec (concat (subvec c 0 i) [(nth c i)] (subvec c i))) c)
                         :del (if (> n 1) (vec (concat (subvec c 0 i) (subvec c (inc i)))) c)
                         :new (assoc c i (rand-nth* rng ops))
                         c)))
                   m (filter meta-op? m))]
    (if (< (.nextDouble rng) noise) (edit rng m' ops) m')))

;; ## Arms

(defn credit
  "Counts an improvement for every distinct rule op of M."
  [counts m]
  (reduce #(update %1 %2 (fnil inc 0)) counts (distinct (remove meta-op? m))))

(defn attempt
  "One Wolfram attempt for a lineage with M = m'. Returns [lineage' improved?]."
  [rng lin m' cap t]
  (let [rule (:rule lin)
        rule' (mutant rng m' rule cap)]
    (if (= rule' rule)
      [lin false]
      (let [f (long (:fit lin))
            f' (ev/fitness rule' cap)]
        (cond
          (> f' f) [(-> lin (assoc :rule rule' :fit f' :m m')
                        (update :accepted inc) (update :improved inc)
                        (update :improved-by credit m') (ev/hits f' (inc t))
                        (update :history conj [(inc t) f' rule']))
                    true]
          (= f' f) [(-> lin (assoc :rule rule' :m m') (update :accepted inc)) false]
          :else [lin false])))))

(defn tournament
  "Worst quarter of lineages replaced by copies of the best quarter (by lifetime,
  ties broken at random)."
  [^SplittableRandom rng lineages]
  (let [q (quot (count lineages) 4)
        order (->> (range (count lineages))
                   (mapv (fn [i] [(- (long (:fit (nth lineages i)))) (.nextDouble rng) i]))
                   sort
                   (mapv peek))
        best (take q order)
        worst (take-last q order)]
    (reduce (fn [ls [b w]] (assoc ls w (assoc (nth ls b) :copied-from b)))
            lineages (map vector best worst))))

(def fresh-lineage
  {:rule ev/null-rule :fit 1 :m wolfram-m :accepted 0 :improved 0 :improved-by {}
   :history []})

(defn snapshot [t lineages ms]
  {:attempt t :fits (mapv :fit lineages) :ms (or ms (mapv :m lineages))})

(defn run-lineages
  [arm {:keys [n steps cap every window]} ^long seed]
  (let [rng (SplittableRandom. seed)
        linked? (#{:linked :linked-tour} arm)
        tour? (#{:control-tour :linked-tour} arm)]
    (loop [ls (vec (repeat n (assoc fresh-lineage :fit (ev/fitness ev/null-rule cap)
                                    :m (if (= arm :fixed-late) late-m wolfram-m))))
           t 0
           traj []]
      (let [traj (if (ev/snapshot-due? t every) (conj traj (snapshot t ls nil)) traj)]
        (if (= t steps)
          {:arm arm :seed seed :trajectory traj :final ls}
          (let [ls (mapv (fn [lin]
                           (first (attempt rng lin (if linked? (child-m rng (:m lin)) (:m lin)) cap t)))
                         ls)
                ls (if (and tour? (zero? (mod (inc t) (long window)))) (tournament rng ls) ls)]
            (recur ls (inc t) traj)))))))

(defn run-split
  "N lineages plus K M's; each round every lineage is tried with a random M, M is
  credited with improvements, and every W rounds the worst quarter of M's is
  replaced by edited copies of the best quarter."
  [arm {:keys [n steps cap every k-m window]} ^long seed]
  (let [rng (SplittableRandom. seed)
        tour? (= arm :split-tour)
        fresh (fn [m] {:m m :uses 0 :improved 0 :gain 0})]
    (loop [ls (vec (repeat n (assoc fresh-lineage :fit (ev/fitness ev/null-rule cap))))
           ms (vec (repeatedly k-m #(fresh (edit rng wolfram-m rule-ops))))
           t 0
           traj []]
      (let [traj (if (ev/snapshot-due? t every) (conj traj (snapshot t ls (mapv :m ms))) traj)]
        (if (= t steps)
          {:arm arm :seed seed :trajectory traj :final ls :ms (mapv :m ms)}
          (let [[ls ms]
                (reduce (fn [[ls ms] i]
                          (let [lin (nth ls i)
                                mi (.nextInt rng (count ms))
                                m (:m (nth ms mi))
                                [lin' improved?] (attempt rng lin m cap t)
                                gain (- (long (:fit lin')) (long (:fit lin)))]
                            [(assoc ls i lin')
                             (update ms mi #(cond-> (update % :uses inc)
                                              improved? (-> (update :improved inc) (update :gain + gain))))]))
                        [ls ms] (range n))
                ms (if (zero? (mod (inc t) (long window)))
                     (let [q (quot (count ms) 4)
                           score (fn [{:keys [uses improved gain]}]
                                   [(/ (double improved) (max 1 (long uses))) gain])
                           ranked (vec (sort-by score #(compare %2 %1) ms))]
                       (mapv fresh
                             (into (mapv :m (subvec ranked 0 (- (count ranked) q)))
                                   (map #(edit rng (:m %) rule-ops) (subvec ranked 0 q)))))
                     ms)
                ls (if (and tour? (zero? (mod (inc t) (long window)))) (tournament rng ls) ls)]
            (recur ls ms (inc t) traj)))))))

;; ## Experiment

(def arms [:control :control-tour :linked :linked-tour :split :fixed-late :split-tour])

(def configs
  {:dev {:n 8 :steps 200 :cap 300 :every 25 :k-m 8 :window 25 :replicates 2
         :out "out/evolvability-2-dev.edn"}
   :final {:n 32 :steps 1500 :cap 2000 :every 50 :k-m 16 :window 25 :replicates 8
           :out "out/evolvability-2.edn"}})

(defn run-arm [arm cfg seed]
  (if (#{:split :split-tour} arm) (run-split arm cfg seed) (run-lineages arm cfg seed)))

(defn run-experiment! [mode]
  (let [cfg (configs mode)
        t0 (System/nanoTime)
        tasks (for [[ai arm] (map-indexed vector arms) rep (range (:replicates cfg))]
                [arm (+ 2026200 (* 100 rep) ai)])
        runs (vec (pmap (fn [[arm seed]] (run-arm arm cfg seed)) tasks))
        result {:config (dissoc cfg :out) :runs runs
                :seconds (/ (- (System/nanoTime) t0) 1e9)}]
    (io/make-parents (:out cfg))
    (spit (:out cfg) (with-out-str (pp/pprint result)))
    (select-keys result [:seconds])))

(defn -main [& [mode]]
  (println (run-experiment! (keyword (or mode "dev"))))
  (shutdown-agents))
