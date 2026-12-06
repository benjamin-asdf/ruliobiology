(ns ruliobiology.evolvability
  "My evolvability angle on ruliobiology, post 1: an evolved parametric mutator M.

  Organisms: symmetric 5-color nearest-neighbor CA rules (74 free cases, white
  stays white), grown from one cell; fitness = lifetime, never-dying = 0.
  Wolfram's rule: keep a mutation when lifetime does not drop.

  Three arms, each N independent R lineages:
    :control  every lineage mutates with a fixed uniform point mutator
    :linked   every lineage carries its own M, which mutates itself (self-adaptive)
    :split    a separate population of M's; each attempt pairs an M with an R,
              M is credited with the improvements it produces, and every W rounds
              the worst quarter of M's is replaced by mutated copies of the best

  Final run:  clojure -M:dev -m ruliobiology.evolvability final
  Dev run:    clojure -M:dev -m ruliobiology.evolvability dev"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pp])
  (:import (java.util SplittableRandom HashSet)))

(set! *warn-on-reflection* true)
(set! *unchecked-math* true)

;; ## Rule space

(def k 5)

(defn neighborhood-index ^long [^long l ^long c ^long r] (+ (* l 25) (* c 5) r))

(def classes
  "Free cases: mirror classes of nonzero neighborhoods, as vectors of table indices."
  (->> (for [l (range k) c (range k) r (range k)
             :let [i (neighborhood-index l c r)
                   j (neighborhood-index r c l)]
             :when (and (pos? i) (<= i j))]
         (vec (distinct [i j])))
       (sort-by first)
       vec))

(def n-free (count classes))

(defn table
  "The 125-entry lookup table for a rule given as its 74 free outcomes."
  ^bytes [rule]
  (let [t (byte-array 125)]
    (dorun (map (fn [cls v] (doseq [i cls] (aset t (int i) (byte v)))) classes rule))
    t))

(def null-rule (vec (repeat n-free 0)))

;; ## Development

(defn lifetime
  "Steps until the pattern grown from one cell dies; -1 when it survives cap
  steps or repeats a row (up to shift), i.e. never dies."
  ^long [rule ^long cap]
  (let [t (table rule)
        n (+ (* 2 cap) 5)
        c (+ cap 2)
        seen (HashSet.)]
    (loop [^bytes a (doto (byte-array n) (aset c (byte 1)))
           ^bytes b (byte-array n)
           lo c hi c step 1]
      (if (> step cap)
        -1
        (let [[nlo nhi]
              (loop [i (dec lo) nlo -1 nhi -1]
                (if (> i (inc hi))
                  [nlo nhi]
                  (let [v (aget t (+ (* 25 (aget a (dec i))) (* 5 (aget a i)) (aget a (inc i))))]
                    (aset b i v)
                    (if (zero? v)
                      (recur (inc i) nlo nhi)
                      (recur (inc i) (if (neg? nlo) i nlo) i)))))
              nlo (long nlo) nhi (long nhi)]
          (if (neg? nlo)
            step
            (let [h (loop [i nlo h (- nhi nlo)]
                      (if (> i nhi) h (recur (inc i) (+ (* h 1000003) (aget b i) 1))))]
              (if (.add seen h)
                (do (java.util.Arrays/fill a (int (dec lo)) (int (+ hi 2)) (byte 0))
                    (recur b a nlo nhi (inc step)))
                -1))))))))

(defn fitness ^long [rule ^long cap]
  (max 0 (lifetime rule cap)))

(defn case-usage
  "For each free case, how often it fires while the pattern develops
  (neighborhoods inside the live region, all-white excluded):
  {:total [...] :early [...]} with early = the first `early` steps."
  [rule ^long cap ^long early]
  (let [t (table rule)
        n (+ (* 2 cap) 5)
        c (+ cap 2)
        cls-of (let [m (int-array 125 -1)]
                 (doseq [[j cls] (map-indexed vector classes) i cls] (aset m (int i) (int j)))
                 m)
        total (long-array n-free)
        early-counts (long-array n-free)]
    (loop [^bytes a (doto (byte-array n) (aset c (byte 1))) ^bytes b (byte-array n) lo c hi c step 1]
      (when (<= step cap)
        (let [[nlo nhi]
              (loop [i (dec lo) nlo -1 nhi -1]
                (if (> i (inc hi))
                  [nlo nhi]
                  (let [idx (+ (* 25 (aget a (dec i))) (* 5 (aget a i)) (aget a (inc i)))
                        j (aget cls-of idx)
                        v (aget t idx)]
                    (when (>= j 0)
                      (aset total j (inc (aget total j)))
                      (when (<= step early) (aset early-counts j (inc (aget early-counts j)))))
                    (aset b i v)
                    (if (zero? v)
                      (recur (inc i) nlo nhi)
                      (recur (inc i) (if (neg? (long nlo)) i nlo) i)))))]
          (when-not (neg? (long nlo))
            (java.util.Arrays/fill a (int (dec lo)) (int (+ hi 2)) (byte 0))
            (recur b a (long nlo) (long nhi) (inc step))))))
    {:total (vec total) :early (vec early-counts)}))

;; ## Mutators
;;
;; M = {:logw [74 log weights] :loglam log λ}. One mutation changes 1 + Poisson(λ)
;; distinct cases, drawn by weight without replacement, each to a uniformly
;; random different color. The uniform point mutator is equal weights, λ = 0.

(def uniform-m {:logw (vec (repeat n-free 0.0)) :loglam Double/NEGATIVE_INFINITY})

(def init-m {:logw (vec (repeat n-free 0.0)) :loglam (Math/log 0.05)})

(defn poisson ^long [^SplittableRandom rng ^double lam]
  (let [l (Math/exp (- lam))]
    (loop [n 0 p (.nextDouble rng)]
      (if (<= p l) n (recur (inc n) (* p (.nextDouble rng)))))))

(defn weights ^doubles [m]
  (double-array (map #(Math/exp (double %)) (:logw m))))

(defn weighted-pick ^long [^SplittableRandom rng ^doubles w]
  (let [total (areduce w i s 0.0 (+ s (aget w i)))
        x (* total (.nextDouble rng))]
    (loop [i 0 acc (aget w 0)]
      (if (or (>= acc x) (= i (dec (alength w)))) i (recur (inc i) (+ acc (aget w (inc i))))))))

(defn mutate-rule
  "Applies M to a rule; returns the mutant."
  [^SplittableRandom rng m rule]
  (let [w (weights m)
        lam (Math/exp (double (:loglam m)))
        n (min n-free (inc (poisson rng lam)))]
    (loop [rule rule i 0]
      (if (= i n)
        rule
        (let [j (weighted-pick rng w)
              old (long (nth rule j))
              new (mod (+ old 1 (.nextInt rng (dec k))) k)]
          (aset w j 0.0)
          (recur (assoc rule j new) (inc i)))))))

(def tau 0.3)

(defn mutate-m
  "Self-adaptive step: log-normal noise on every weight and on λ."
  [^SplittableRandom rng m]
  {:logw (mapv #(+ (double %) (* tau (.nextGaussian rng))) (:logw m))
   :loglam (min 2.0 (+ (double (:loglam m)) (* tau (.nextGaussian rng))))})

(defn normalized
  "Weights as probabilities, for reporting."
  [m]
  (let [w (vec (weights m)) s (reduce + w)] (mapv #(/ (double %) s) w)))

;; ## Arms

(defn snapshot-due? [^long attempt ^long every] (zero? (mod attempt every)))

(def thresholds [10 100 300 1000])

(defn hits
  "Records the attempt at which a lineage first reaches each threshold lifetime."
  [lineage ^long fit ^long attempt]
  (reduce (fn [lin ^long t]
            (if (and (>= fit t) (not (get-in lin [:first-hit t])))
              (assoc-in lin [:first-hit t] attempt)
              lin))
          lineage thresholds))

(defn run-lineages
  "N independent Wolfram lineages; :control uses the fixed uniform M, :linked a
  self-adapting M per lineage. Returns trajectories and final states."
  [arm {:keys [n steps cap every]} ^long seed]
  (let [rng (SplittableRandom. seed)]
    (loop [lineages (vec (repeat n {:rule null-rule :fit (fitness null-rule cap)
                                    :m (if (= arm :control) uniform-m init-m)
                                    :accepted 0 :improved 0}))
           attempt 0
           traj []]
      (let [traj (if (snapshot-due? attempt every)
                   (conj traj {:attempt attempt
                               :fits (mapv :fit lineages)
                               :ms (when (= arm :linked) (mapv (comp normalized :m) lineages))
                               :lams (mapv (comp #(Math/exp (double %)) :loglam :m) lineages)
                               :rules (mapv :rule lineages)})
                   traj)]
        (if (= attempt steps)
          {:arm arm :seed seed :trajectory traj
           :final (mapv #(update % :m normalized) lineages)}
          (recur (mapv (fn [{:keys [rule m] :as lin}]
                         (let [m' (if (= arm :linked) (mutate-m rng m) m)
                               rule' (mutate-rule rng m' rule)
                               f (long (:fit lin))
                               f' (fitness rule' cap)]
                           (if (>= f' f)
                             (cond-> (assoc lin :rule rule' :fit f' :m m' :accepted (inc (long (:accepted lin))))
                               (> f' f) (-> (update :improved inc) (hits f' (inc attempt))))
                             lin)))
                       lineages)
                 (inc attempt)
                 traj))))))

(defn run-split
  "N Wolfram lineages of R plus a population of K M's. Each round every R gets
  one attempt with a random M; M is credited with strict improvements. Every W
  rounds the worst quarter of M's (improvements per use, ties by lifetime
  gained) is replaced by mutated copies of the best quarter."
  [{:keys [n steps cap every k-m window]} ^long seed]
  (let [rng (SplittableRandom. seed)
        fresh (fn [m] {:m m :uses 0 :improved 0 :gain 0})]
    (loop [rs (vec (repeat n {:rule null-rule :fit (fitness null-rule cap) :accepted 0 :improved 0}))
           ms (vec (repeatedly k-m #(fresh (mutate-m rng init-m))))
           attempt 0
           traj []]
      (let [traj (if (snapshot-due? attempt every)
                   (conj traj {:attempt attempt
                               :fits (mapv :fit rs)
                               :ms (mapv (comp normalized :m) ms)
                               :lams (mapv (comp #(Math/exp (double %)) :loglam :m) ms)
                               :rules (mapv :rule rs)})
                   traj)]
        (if (= attempt steps)
          {:arm :split :seed seed :trajectory traj
           :final (mapv #(assoc % :m nil) rs)
           :ms (mapv (comp normalized :m) ms)}
          (let [[rs ms]
                (reduce (fn [[rs ms] i]
                          (let [{:keys [rule] :as r} (nth rs i)
                                mi (.nextInt rng (count ms))
                                rule' (mutate-rule rng (:m (nth ms mi)) rule)
                                f (long (:fit r))
                                f' (fitness rule' cap)
                                ms (update ms mi #(-> % (update :uses inc)
                                                      (cond-> (> f' f) (-> (update :improved inc)
                                                                           (update :gain + (- f' f))))))]
                            [(if (>= f' f)
                               (assoc rs i (cond-> (assoc r :rule rule' :fit f' :accepted (inc (long (:accepted r))))
                                             (> f' f) (-> (update :improved inc) (hits f' (inc attempt)))))
                               rs)
                             ms]))
                        [rs ms] (range n))
                ms (if (zero? (mod (inc attempt) (long window)))
                     (let [q (quot (count ms) 4)
                           score (fn [{:keys [uses improved gain]}]
                                   [(/ (double improved) (max 1 (long uses))) gain])
                           ranked (vec (sort-by score #(compare %2 %1) ms))
                           best (subvec ranked 0 (- (count ranked) q))
                           kids (mapv #(fresh (mutate-m rng (:m %))) (subvec ranked 0 q))]
                       (mapv (comp fresh :m) (into best kids)))
                     ms)]
            (recur rs ms (inc attempt) traj)))))))

;; ## Experiment

(def configs
  {:dev {:n 4 :steps 100 :cap 300 :every 25 :class-every 50 :k-m 8 :window 10 :replicates 2
         :out "out/evolvability-1-dev.edn"}
   :final {:n 32 :steps 1500 :cap 2000 :every 50 :class-every 250 :k-m 16 :window 25 :replicates 8
           :out "out/evolvability-1.edn"}})

(defn run-arm [arm cfg seed]
  (if (= arm :split) (run-split cfg seed) (run-lineages arm cfg seed)))

(def early-steps 30)

(defn case-classes
  "One char per free case: 0 = never fires (mutating it is neutral),
  1 = fires only after the first 30 steps, 2 = fires within the first 30 steps."
  [rule cap]
  (let [{:keys [total early]} (case-usage rule cap early-steps)]
    (apply str (map (fn [t e] (cond (pos? (long e)) 2 (pos? (long t)) 1 :else 0)) total early))))

(defn annotated
  "Adds case classes to every snapshot at a multiple of class-every and drops the
  rules elsewhere, to keep the cache small."
  [run {:keys [cap class-every]}]
  (update run :trajectory
          (fn [traj]
            (mapv (fn [{:keys [attempt rules] :as s}]
                    (if (zero? (mod (long attempt) (long class-every)))
                      (assoc s :classes (mapv #(case-classes % cap) rules))
                      (dissoc s :rules)))
                  traj))))

(defn run-experiment!
  [mode]
  (let [cfg (configs mode)
        t0 (System/nanoTime)
        tasks (for [arm [:control :linked :split] rep (range (:replicates cfg))]
                [arm (+ 2026000 (* 100 rep) (case arm :control 1 :linked 2 :split 3))])
        runs (vec (pmap (fn [[arm seed]] (annotated (run-arm arm cfg seed) cfg)) tasks))
        result {:config (dissoc cfg :out) :runs runs
                :seconds (/ (- (System/nanoTime) t0) 1e9)}]
    (io/make-parents (:out cfg))
    (spit (:out cfg) (with-out-str (pp/pprint result)))
    (select-keys result [:seconds])))

(defn cached [path] (edn/read-string (slurp path)))

(defn -main [& [mode]]
  (println (run-experiment! (keyword (or mode "dev"))))
  (shutdown-agents))
