(ns ruliobiology.recombination-complete
  "Recombination, complete in two defined senses.

  1. All children of a pair. Two cousins A and B descend from one founder and
     differ in d cases. A child that copies every case from A or from B is one of
     2^d genomes, and for small d all of them can be grown. Each pair's table of
     2^d lifetimes is the complete space of what any case-copying scheme,
     deterministic or not, can produce from that pair.

     Cousins: a founder climbs from the null rule; two branches climb on
     separately until each differs from the founder in `changes` cases (the
     last state with at most that many, so d is at most twice `changes`).
     Differences in cases a branch never uses are reverted to the founder's
     outcome first (that cannot change its pattern), so every remaining
     difference sits in a case that fires.

  2. All small programs. A scheme is a finite-state machine that walks the
     differing cases in genome order. At each one it reads a symbol, emits A or B
     (whose outcome the child takes) and moves to its next state. Two alphabets:
       :blind  one symbol (\"here is a difference\"); all machines with 1 to 5 states
       :usage  four symbols (does the recipient use the case early, does the
               donor); all machines with 1 and 2 states
     Every machine is scored on every cousin cross by looking its child up in the
     tables of 1, so no further organism is grown.

  Final run:  clojure -M:dev -m ruliobiology.recombination-complete final
  Dev run:    clojure -M:dev -m ruliobiology.recombination-complete dev"
  (:require [ruliobiology.evolvability :as ev]
            [ruliobiology.recombination :as rc])
  (:import (java.util SplittableRandom)))

(set! *warn-on-reflection* true)

;; ## Cousins

(defn differing [a b]
  (filterv #(not= (nth a %) (nth b %)) (range rc/n)))

(defn cleaned
  "rule with the founder's outcome in every case its own development never uses."
  [founder rule cap]
  (mapv (fn [f r used] (if (zero? (long used)) f r)) founder rule (rc/usage rule cap)))

(defn branch
  "Climbs on from the founder until the cleaned rule differs from it in
  `changes` cases, or the attempts run out. Returns the last cleaned rule that
  differs in at most `changes` cases: one accepted mutation can bring several
  drifted cases into use at once and overshoot."
  [^SplittableRandom rng founder {:keys [changes branch-attempts cap]}]
  (let [attempts (long branch-attempts)
        changes (long changes)]
    (loop [rule founder f (ev/fitness founder cap) i 0 within founder]
      (let [clean (cleaned founder rule cap)
            distance (count (differing founder clean))
            within (if (<= distance changes) clean within)]
        (if (or (= i attempts) (>= distance changes))
          within
          (let [[rule f i]
                (loop [i i]
                  (if (= i attempts)
                    [rule f i]
                    (let [rule' (ev/mutate-rule rng ev/uniform-m rule)
                          f' (ev/fitness rule' cap)]
                      (if (>= f' f) [rule' f' (inc i)] (recur (inc i))))))]
            (recur rule (long f) (long i) within)))))))

(defn child-of-mask
  "a with b's outcome at the differing cases whose bit is set in mask."
  [a b diff ^long mask]
  (reduce (fn [rule [t case]] (if (bit-test mask (long t)) (assoc rule case (nth b case)) rule))
          a (map-indexed vector diff)))

(defn cousin-pair
  "One family: founder, cousins a and b, and, when they differ in 1 to max-d
  cases, the lifetimes of all 2^d children (index = mask, bit t = take b's
  outcome at the t-th differing case; -1 = never dies)."
  [{:keys [founder-attempts cap max-d] :as cfg} family ^long seed]
  (let [rng (SplittableRandom. (+ seed (* 1000 (long family))))
        founder (rc/climbed rng ev/null-rule founder-attempts cap)
        a (branch (.split rng) founder cfg)
        b (branch (.split rng) founder cfg)
        diff (differing a b)
        d (count diff)]
    (cond-> {:family family
             :founder (rc/organism founder cap)
             :a (rc/organism a cap) :b (rc/organism b cap)
             :diff diff
             :from-a (count (differing founder a)) :from-b (count (differing founder b))}
      (<= 1 d (long max-d))
      (assoc :lifetimes
             (->> (range (bit-shift-left 1 d))
                  (partition-all 256)
                  (pmap (fn [masks] (mapv #(ev/lifetime (child-of-mask a b diff %) cap) masks)))
                  (apply concat)
                  vec)))))

;; ## Crosses: a pair seen from one side

(defn early-bit ^long [organism case]
  (if (= 2 (long (nth (:usage organism) case))) 1 0))

(defn crosses
  "Both orientations of every pair that has a table. lifetimes is re-indexed so
  that bit t of the index means: take the donor's outcome."
  [pairs]
  (vec (for [{:keys [a b diff lifetimes family]} pairs
             :when lifetimes
             [recipient donor flip?] [[a b false] [b a true]]
             :let [d (count diff)
                   full (dec (bit-shift-left 1 d))]]
         {:family family :d d :recipient recipient :donor donor :diff diff
          :recipient-fit (:fit recipient)
          :best-parent (max (long (:fit a)) (long (:fit b)))
          :symbols {:blind (long-array d)
                    :usage (long-array (map #(+ (* 2 (early-bit recipient %)) (early-bit donor %)) diff))}
          :lifetimes (long-array (if flip?
                                   (map #(nth lifetimes (bit-xor full (long %))) (range (inc full)))
                                   lifetimes))})))

(defn gain? [cross ^long mask]
  (> (aget ^longs (:lifetimes cross) mask) (long (:best-parent cross))))

(defn kept? [cross ^long mask]
  (>= (aget ^longs (:lifetimes cross) mask) (long (:recipient-fit cross))))

(defn score
  "[gains kept] of one mask per cross, each split by family parity:
  [gains-even gains-odd kept-even kept-odd]."
  [crosses masks]
  (reduce (fn [[g0 g1 k0 k1] [cross mask]]
            (let [even (even? (long (:family cross)))
                  g (if (gain? cross mask) 1 0)
                  k (if (kept? cross mask) 1 0)]
              (if even [(+ g0 g) g1 (+ k0 k) k1] [g0 (+ g1 g) k0 (+ k1 k)])))
          [0 0 0 0] (map vector crosses masks)))

;; ## Machines

(def alphabets {:blind 1 :usage 4})

(defn machine-count ^long [^long states ^long symbols]
  (long (Math/pow (* 2 states) (* states symbols))))

(defn machine
  "Machine number `index` as its table: entry (state * symbols + symbol) =
  2 * next-state + output, output 1 = take the donor's outcome."
  ^longs [^long index ^long states ^long symbols]
  (let [base (* 2 states)
        table (long-array (* states symbols))]
    (loop [i 0 n index]
      (when (< i (alength table))
        (aset table i (rem n base))
        (recur (inc i) (quot n base))))
    table))

(defn machine-mask
  "The mask a machine writes along a cross's differing cases, from state 0."
  ^long [^longs table ^long symbols ^longs input]
  (loop [t 0 state 0 mask 0]
    (if (= t (alength input))
      mask
      (let [e (aget table (+ (* state symbols) (aget input t)))]
        (recur (inc t) (quot e 2) (if (odd? e) (bit-or mask (bit-shift-left 1 t)) mask))))))

(defn machine-scores
  "One score vector per machine of the class, in index order."
  [crosses alphabet ^long states]
  (let [symbols (long (alphabets alphabet))]
    (->> (range (machine-count states symbols))
         (partition-all 2048)
         (pmap (fn [indices]
                 (mapv (fn [index]
                         (let [table (machine index states symbols)]
                           (score crosses (map #(machine-mask table symbols (get-in % [:symbols alphabet])) crosses))))
                       indices)))
         (apply concat)
         vec)))

(defn scheme-mask
  "The mask of one of the cut, dominance or usage schemes on a cross."
  ^long [scheme {:keys [recipient donor diff]}]
  (let [kid (rc/child scheme recipient donor)]
    (reduce (fn [^long mask [t case]]
              (if (= (nth kid case) (nth (:rule donor) case)) (bit-or mask (bit-shift-left 1 (long t))) mask))
            0 (map-indexed vector diff))))

(defn scheme-scores [crosses]
  (->> rc/schemes
       (partition-all 64)
       (pmap (fn [schemes] (mapv (fn [scheme] (score crosses (map #(scheme-mask scheme %) crosses))) schemes)))
       (apply concat)
       vec))

;; ## Experiment

(def configs
  {:dev {:families 4 :founder-attempts 100 :branch-attempts 300 :changes 4 :max-d 8 :cap 300
         :machines {:blind [1 2 3] :usage [1]}
         :out "out/recombination-complete-dev.edn"}
   :final {:families 24 :founder-attempts 300 :branch-attempts 3000 :changes 7 :max-d 14 :cap 2000
           :machines {:blind [1 2 3 4 5] :usage [1 2]}
           :out "out/recombination-complete.edn"}})

(def seed 20261208)

(defn run-experiment! [mode]
  (let [cfg (configs mode)
        t0 (System/nanoTime)
        seconds #(/ (- (System/nanoTime) t0) 1e9)
        pairs (mapv #(cousin-pair cfg % seed) (range (:families cfg)))
        t-tables (seconds)
        cs (crosses pairs)
        machines (into {} (for [[alphabet sizes] (:machines cfg) states sizes]
                            [[alphabet states] (machine-scores cs alphabet states)]))
        result {:config (dissoc cfg :out) :seed seed
                :cousins pairs
                :machine-scores machines
                :scheme-scores (scheme-scores cs)
                :complete-seconds {:tables t-tables :total (seconds)}}]
    (spit (:out cfg) (pr-str result))
    {:seconds (:complete-seconds result)
     :pairs (mapv (juxt #(get-in % [:a :fit]) #(get-in % [:b :fit]) (comp count :diff)) pairs)
     :children (reduce + (map (comp count :lifetimes) pairs))}))

(defn -main [& [mode]]
  (println (run-experiment! (keyword (or mode "dev"))))
  (shutdown-agents))
