(ns ruliobiology.recombination
  "The space of all possible recombination schemes (angles 3 and 4 of the
  evolvability series: symbiogenesis and sex).

  Testbed as in the evolvability posts: symmetric 5-color nearest-neighbor CA
  rules (74 free cases), grown from one cell, fitness = lifetime, never-dying = 0.

  A recombination scheme is a deterministic program that takes two parents A and
  B and writes a child, case by case, from A's or B's outcome. Three families,
  each small enough to enumerate completely, differing in what the scheme reads:

    [:cut i j]       reads the position: B's outcomes on cases [i, j), A's elsewhere.
                     All 2,775 one- and two-point crossovers.
    [:dominance id]  reads the two outcomes: where the parents differ, one color of
                     each of the 10 color pairs always wins. All 1,024 tournaments.
    [:usage id]      reads development: each parent uses a case never (0), only
                     after step 30 (1), or within the first 30 steps (2). One bit
                     per (A's class, B's class) says whose outcome the child takes.
                     All 512 schemes. Symbiogenesis as sketched in the overview
                     (A's outcomes on A's cases, B's on B's) is one of them.

  Parents: families of hill-climbed organisms. Each family has one founder
  lineage that is forked into siblings, so pairs come related and unrelated.

  Every scheme is applied to every ordered pair of parents. Then the best scheme
  of each family runs inside adaptive evolution against Wolfram's hill climber.

  Final runs: clojure -M:dev -m ruliobiology.recombination final             ;; enumeration
              clojure -M:dev -m ruliobiology.recombination final evolution   ;; reads its cache
  Dev runs:   the same with dev"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [ruliobiology.evolvability :as ev])
  (:import (java.util SplittableRandom)
           (java.util.concurrent ConcurrentHashMap)))

(set! *warn-on-reflection* true)

(def n ev/n-free)

;; ## Parents

(defn usage
  "Usage class per case: 0 never fires, 1 fires only after step 30, 2 fires
  within the first 30 steps."
  [rule cap]
  (mapv #(- (int %) (int \0)) (ev/case-classes rule cap)))

(defn organism [rule cap]
  {:rule rule :fit (ev/fitness rule cap) :usage (usage rule cap)})

(defn climbed
  "Wolfram's hill climber: `attempts` point mutations, kept when lifetime does
  not drop."
  [^SplittableRandom rng rule ^long attempts ^long cap]
  (loop [rule rule f (ev/fitness rule cap) i 0]
    (if (= i attempts)
      rule
      (let [rule' (ev/mutate-rule rng ev/uniform-m rule)
            f' (ev/fitness rule' cap)]
        (if (>= f' f) (recur rule' f' (inc i)) (recur rule f (inc i)))))))

(defn families
  "Parents: per family one founder climbed from the null rule, then forked into
  siblings that climb on independently."
  [{:keys [n-families n-siblings founder-attempts sibling-attempts cap]} ^long seed]
  (->> (range n-families)
       (pmap (fn [f]
               (let [rng (SplittableRandom. (+ seed (* 1000 (long f))))
                     founder (climbed rng ev/null-rule founder-attempts cap)]
                 (vec (for [s (range n-siblings)]
                        (assoc (organism (climbed (.split rng) founder sibling-attempts cap) cap)
                               :family f :sibling s))))))
       (apply concat)
       vec))

;; ## Schemes

(def cut-schemes
  (vec (for [i (range n) j (range (inc i) (inc n))] [:cut i j])))

(def color-pairs
  (vec (for [p (range ev/k) q (range (inc p) ev/k)] [p q])))

(def color-pair-index
  (into {} (map-indexed (fn [i pq] [pq i])) color-pairs))

(def dominance-schemes (mapv #(vector :dominance %) (range (bit-shift-left 1 (count color-pairs)))))

(def usage-schemes (mapv #(vector :usage %) (range 512)))

(def schemes (vec (concat cut-schemes dominance-schemes usage-schemes)))

(defn usage-bit ^long [^long ua ^long ub] (+ (* 3 ua) ub))

(def merge-scheme
  "Symbiogenesis as sketched in the series overview: B's outcome on the cases
  only B uses, A's everywhere else."
  [:usage (bit-or (bit-shift-left 1 (usage-bit 0 1)) (bit-shift-left 1 (usage-bit 0 2)))])

(defn child
  "The child rule of recipient A and donor B under a scheme."
  [[family x y] a b]
  (let [ra (:rule a) rb (:rule b)]
    (case family
      :cut (-> (subvec ra 0 x) (into (subvec rb x y)) (into (subvec ra y)))
      :dominance (mapv (fn [^long p ^long q]
                         (if (= p q)
                           p
                           (let [lo (min p q) hi (max p q)]
                             (if (bit-test (long x) (long (color-pair-index [lo hi]))) hi lo))))
                       ra rb)
      :usage (mapv (fn [p q ua ub] (if (bit-test (long x) (usage-bit ua ub)) q p))
                   ra rb (:usage a) (:usage b)))))

(defn shuffled [^SplittableRandom rng xs]
  (loop [v (vec xs) i (dec (count xs))]
    (if (pos? i)
      (let [j (.nextInt rng (inc i))]
        (recur (assoc v i (nth v j) j (nth v i)) (dec i)))
      v)))

(defn uniform-child
  "Uniform crossover: every case from A or B with probability 1/2."
  [^SplittableRandom rng a b]
  (mapv (fn [p q] (if (.nextBoolean rng) q p)) (:rule a) (:rule b)))

(defn shuffled-child
  "Control for a scheme's child: as many of B's differing outcomes as the scheme
  took, at random differing cases instead of the scheme's."
  [^SplittableRandom rng a b kid]
  (let [ra (:rule a) rb (:rule b)
        differing (filterv #(not= (nth ra %) (nth rb %)) (range n))
        taken (count (filter #(= (nth kid %) (nth rb %)) differing))
        from-b (set (take taken (shuffled rng differing)))]
    (mapv #(if (from-b %) (nth rb %) (nth ra %)) (range n))))

;; ## Enumeration

(defn memo-lifetime
  "Raw lifetime (-1 = never dies), cached per rule."
  ^long [^ConcurrentHashMap cache rule ^long cap]
  (or (.get cache rule)
      (let [l (ev/lifetime rule cap)]
        (.put cache rule l)
        l)))

(defn ordered-pairs [parents]
  (vec (for [i (range (count parents)) j (range (count parents)) :when (not= i j)] [i j])))

(defn rows
  "One row per item: f applied to every ordered pair, in parallel over items."
  [items f]
  (->> items (partition-all 64) (pmap #(mapv f %)) (apply concat) vec))

(defn scheme-row [cache parents pairs cap scheme]
  (mapv (fn [[i j]] (memo-lifetime cache (child scheme (nth parents i) (nth parents j)) cap)) pairs))

(defn gain-rate
  "Share of ordered pairs whose child outlives both parents."
  [parents pairs row]
  (/ (double (count (filter true? (map (fn [[i j] ^long l]
                                         (> l (max (long (:fit (nth parents i))) (long (:fit (nth parents j))))))
                                       pairs row))))
     (count pairs)))

(defn kept-rate
  "Share of ordered pairs whose child dies and lives at least as long as the
  recipient A: what A's lineage would keep."
  [parents pairs row]
  (/ (double (count (filter true? (map (fn [[i _] ^long l] (>= l (long (:fit (nth parents i))))) pairs row))))
     (count pairs)))

(defn best-scheme
  "The scheme of a family with the highest gain rate; ties go to the higher
  kept rate, then to the earlier scheme."
  [parents pairs schemes lifetimes family]
  (->> (map vector schemes lifetimes)
       (filter #(= family (ffirst %)))
       (sort-by (fn [[_ row]] [(- (gain-rate parents pairs row)) (- (kept-rate parents pairs row))]))
       ffirst))

(defn mutant-counts
  "Point mutants of one parent: how many live longer, as long, shorter, forever."
  [parent ^long mutants ^long cap ^long seed]
  (let [rng (SplittableRandom. seed)
        f (long (:fit parent))]
    (frequencies
     (repeatedly mutants
                 #(let [l (ev/lifetime (ev/mutate-rule rng ev/uniform-m (:rule parent)) cap)]
                    (cond (neg? l) :immortal (> l f) :gain (= l f) :same :else :lower))))))

;; ## Evolution with recombination

(defn offspring
  "One attempt of lineage i: with probability p-sex a child with a random other
  lineage under `scheme` (:uniform = uniform crossover), else a point mutant.
  Returns [rule kind partner-lifetime]."
  [^SplittableRandom rng scheme p-sex population i]
  (let [i (long i)
        a (nth population i)]
    (if (and scheme (< (.nextDouble rng) (double p-sex)))
      (let [j (mod (+ i 1 (.nextInt rng (dec (count population)))) (count population))
            b (nth population j)]
        [(if (= scheme :uniform) (uniform-child rng a b) (child scheme a b)) :sex (:fit b)])
      [(ev/mutate-rule rng ev/uniform-m (:rule a)) :mutation 0])))

(defn run-population
  "N lineages from the null rule. Every round each lineage makes one attempt
  against the population as it stood at the start of the round, and keeps the
  result when its lifetime does not drop. scheme nil = Wolfram's hill climber.
  The tally counts, per kind of attempt, tries, kept results, gains (longer
  lifetime than before) and gains above the partner's lifetime too."
  [arm scheme {:keys [n steps cap every p-sex]} ^long seed]
  (let [rng (SplittableRandom. seed)
        reads-usage? (and (vector? scheme) (= :usage (first scheme)))
        fresh (fn [rule fit] (cond-> {:rule rule :fit fit} reads-usage? (assoc :usage (usage rule cap))))
        zero {:tries 0 :kept 0 :gains 0 :above-both 0}]
    (loop [population (vec (repeat n (fresh ev/null-rule (ev/fitness ev/null-rule cap))))
           attempt 0
           traj []
           tally {:sex zero :mutation zero}]
      (let [traj (if (ev/snapshot-due? attempt every)
                   (conj traj {:attempt attempt :fits (mapv :fit population)})
                   traj)]
        (if (= attempt steps)
          {:arm arm :scheme scheme :seed seed :trajectory traj :tally tally
           :final (mapv #(select-keys % [:rule :fit]) population)}
          (let [[population tally]
                (reduce (fn [[next-population tally] i]
                          (let [lin (nth population i)
                                [rule' kind partner-fit] (offspring rng scheme p-sex population i)
                                f (long (:fit lin))
                                f' (if (= rule' (:rule lin)) f (ev/fitness rule' cap))
                                tally (-> tally
                                          (update-in [kind :tries] inc)
                                          (cond-> (and (>= f' f) (not= rule' (:rule lin))) (update-in [kind :kept] inc)
                                                  (> f' f) (update-in [kind :gains] inc)
                                                  (> f' (max f (long partner-fit))) (update-in [kind :above-both] inc)))]
                            [(if (and (>= f' f) (not= rule' (:rule lin)))
                               (assoc next-population i (fresh rule' f'))
                               next-population)
                             tally]))
                        [population tally] (range n))]
            (recur population (inc attempt) traj tally)))))))

;; ## Experiment

(def configs
  {:dev {:n-families 3 :n-siblings 2 :founder-attempts 300 :sibling-attempts 100 :cap 300
         :mutants 50 :uniform-rows 4 :shuffle-rows 2
         :population {:n 6 :steps 100 :cap 300 :every 25 :p-sex 0.2 :replicates 2}
         :out "out/recombination-dev.edn" :evolution-out "out/recombination-evolution-dev.edn"}
   :final {:n-families 8 :n-siblings 3 :founder-attempts 1000 :sibling-attempts 500 :cap 2000
           :mutants 2000 :uniform-rows 32 :shuffle-rows 16
           :population {:n 32 :steps 1500 :cap 2000 :every 50 :p-sex 0.2 :replicates 8}
           :out "out/recombination.edn" :evolution-out "out/recombination-evolution.edn"}})

(def seed 20261207)

(def clone-scheme
  "Control: the child is a copy of B. With the acceptance rule this is
  selection between lineages, not recombination."
  [:usage 511])

(defn run-enumeration!
  "Every scheme on every ordered pair of parents, plus the baselines."
  [mode]
  (let [{:keys [cap mutants uniform-rows shuffle-rows] :as cfg} (configs mode)
        t0 (System/nanoTime)
        seconds #(/ (- (System/nanoTime) t0) 1e9)
        parents (families cfg seed)
        pairs (ordered-pairs parents)
        cache (ConcurrentHashMap.)
        lifetimes (rows schemes #(scheme-row cache parents pairs cap %))
        t-enumeration (seconds)
        pair-rng (fn [^long salt ^long row ^long p] (SplittableRandom. (+ seed (* 7919 salt) (* 104729 row) p)))
        uniform (rows (range uniform-rows)
                      (fn [r] (vec (map-indexed
                                    (fn [p [i j]]
                                      (memo-lifetime cache (uniform-child (pair-rng 1 r p) (nth parents i) (nth parents j)) cap))
                                    pairs))))
        best (into {} (for [family [:cut :dominance :usage]]
                        [family (best-scheme parents pairs schemes lifetimes family)]))
        shuffle-control
        (into {} (for [[salt scheme] (map-indexed vector (vals best))]
                   [scheme
                    (rows (range shuffle-rows)
                          (fn [r] (vec (map-indexed
                                        (fn [p [i j]]
                                          (let [a (nth parents i) b (nth parents j)]
                                            (memo-lifetime cache (shuffled-child (pair-rng (+ 2 (long salt)) r p) a b (child scheme a b)) cap)))
                                        pairs))))]))
        mutation (vec (pmap (fn [i] (mutant-counts (nth parents i) mutants cap (+ seed 500000 (long i))))
                            (range (count parents))))
        result {:config (dissoc cfg :out :evolution-out :population) :seed seed
                :parents parents :pairs pairs
                :schemes schemes :lifetimes lifetimes
                :uniform uniform :best best :shuffle-control shuffle-control :mutation mutation
                :seconds {:enumeration t-enumeration :total (seconds)}}]
    (io/make-parents (:out cfg))
    (spit (:out cfg) (pr-str result))
    {:seconds (:seconds result) :best best :children (.size cache)
     :parent-lifetimes (mapv :fit parents)}))

(defn cached [path] (edn/read-string (slurp path)))

(defn run-evolution!
  "Adaptive evolution with each family's best scheme (read from the enumeration
  cache) against the hill climber and the controls."
  [mode]
  (let [{:keys [population out evolution-out]} (configs mode)
        t0 (System/nanoTime)
        best (:best (cached out))
        arms [[:mutation nil] [:clone clone-scheme] [:uniform :uniform] [:merge merge-scheme]
              [:best-cut (best :cut)] [:best-dominance (best :dominance)] [:best-usage (best :usage)]]
        runs (vec (pmap (fn [[[arm scheme] rep]]
                          (run-population arm scheme population (+ seed 900000 (* 100 (long rep)))))
                        (for [arm arms rep (range (:replicates population))] [arm rep])))
        result {:population population :runs runs :evolution-seconds (/ (- (System/nanoTime) t0) 1e9)}]
    (spit evolution-out (pr-str result))
    (select-keys result [:evolution-seconds])))

(defn -main [& [mode step]]
  (println (case step
             "evolution" (run-evolution! (keyword mode))
             (run-enumeration! (keyword (or mode "dev")))))
  (shutdown-agents))
