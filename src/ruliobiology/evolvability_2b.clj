(ns ruliobiology.evolvability-2b
  "Hardening part 2: controls for the claim that selection on M finds better
  mutation operators than Wolfram's.

  The evolved M's of the split arm carry about 1.5 to 1.9 rule ops per attempt,
  and Wolfram reports that more mutations per step already help (Nov 2025,
  appendix). So each control removes one ingredient of the split arm:

    :two-point       fixed M = [[:point] [:point]]: more mutations, no language, no selection
    :random-m        every attempt a fresh random M of 1 or 2 rule ops: the language and
                     the op count, no selection
    :replay-shuffled every attempt an M drawn from all M's the split run of the same
                     replicate ever held: composition and length, but no timing
    :replay-timed    every attempt an M drawn from what that split run held at the same
                     time: composition, length and timing, but no feedback from this run
    :schedule        hand-written: [[:point :early]] for the first 200 attempts, then
                     [[:point :late]]

  Same seeds scheme, testbed and acceptance as part 2. Reads the part 2 cache for
  the replay arms.

  Also measures Wolfram's conservation of development (Endless Forms, 2026):
  for each lineage, how many initial rows of development all breakthrough rules
  from attempt 500 on share.

  Final run:  clojure -J-Xmx6g -M:dev -m ruliobiology.evolvability-2b final"
  (:require [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [ruliobiology.evolvability :as ev]
            [ruliobiology.evolvability-2 :as ev2])
  (:import (java.util SplittableRandom)))

(set! *warn-on-reflection* true)

(def arms [:two-point :random-m :replay-shuffled :replay-timed :schedule])

(def switch-at 200)

(defn random-m [^SplittableRandom rng]
  (vec (repeatedly (inc (.nextInt rng 2)) #(ev2/rand-nth* rng ev2/rule-ops))))

(defn split-pools
  "For each replicate, the split run's M's: {:all [m ...] :by-time {t [m ...]}}."
  [part2 arm]
  (vec (for [run (:runs part2) :when (= arm (:arm run))]
         (let [snaps (:trajectory run)]
           {:all (vec (mapcat :ms snaps))
            :by-time (into (sorted-map) (map (juxt :attempt :ms)) snaps)}))))

(defn timed-pool [by-time ^long t]
  (val (first (rsubseq by-time <= t))))

(defn m-for
  "The M used for one attempt at time t."
  [arm ^SplittableRandom rng pool ^long t]
  (case arm
    :two-point [[:point] [:point]]
    :random-m (random-m rng)
    :replay-shuffled (ev2/rand-nth* rng (:all pool))
    :replay-timed (ev2/rand-nth* rng (timed-pool (:by-time pool) t))
    :schedule (if (< t switch-at) [[:point :early]] [[:point :late]])))

(defn run-control-arm
  [arm {:keys [n steps cap every]} ^long seed pool]
  (let [rng (SplittableRandom. seed)]
    (loop [ls (vec (repeat n (assoc ev2/fresh-lineage :fit (ev/fitness ev/null-rule cap))))
           t 0
           traj []]
      (let [traj (if (ev/snapshot-due? t every) (conj traj (ev2/snapshot t ls [])) traj)]
        (if (= t steps)
          {:arm arm :seed seed :trajectory traj :final ls}
          (recur (mapv (fn [lin] (first (ev2/attempt rng lin (m-for arm rng pool t) cap t))) ls)
                 (inc t)
                 traj))))))

;; ## Conservation of development

(defn rows
  "The first d rows of development from one cell, each as a vector of the live
  cells' colors, offset from the seed column."
  [rule ^long d]
  (let [t (ev/table rule)
        w (+ (* 2 d) 5)
        c (+ d 2)]
    (loop [^bytes a (doto (byte-array w) (aset c (byte 1))) step 0 out []]
      (if (= step d)
        out
        (let [b (byte-array w)]
          (doseq [i (range 1 (dec w))]
            (aset b i (aget t (+ (* 25 (aget a (dec i))) (* 5 (aget a i)) (aget a (inc i))))))
          (recur b (inc step) (conj out (vec a))))))))

(defn conserved-depth
  "How many initial rows all rules share (max d-max)."
  [rules ^long d-max]
  (let [rs (map #(rows % d-max) rules)]
    (or (first (for [d (range d-max) :when (apply not= (map #(nth % d) rs))] d)) d-max)))

(def conservation-from 500)

(def d-max 60)

(defn lineage-conservation
  "Conserved depth over the breakthrough rules from attempt conservation-from on,
  plus the rule held then; nil when there are fewer than 2 such rules."
  [lin]
  (let [hist (:history lin)
        before (last (filter #(< (long (first %)) conservation-from) hist))
        after (filter #(>= (long (first %)) conservation-from) hist)
        rules (cond->> (map peek after) before (cons (peek before)))]
    (when (>= (count rules) 2)
      {:depth (conserved-depth rules d-max) :breakthroughs (count after)})))

;; ## Experiment

(def configs
  {:dev (assoc (ev2/configs :dev) :out "out/evolvability-2b-dev.edn"
               :part2 "out/evolvability-2-dev.edn")
   :final (assoc (ev2/configs :final) :out "out/evolvability-2b.edn"
                 :part2 "out/evolvability-2.edn")})

(defn conservation [runs]
  (into {} (for [[arm rs] (group-by :arm runs)]
             [arm (vec (for [r rs] (mapv lineage-conservation (:final r))))])))

(defn run-experiment! [mode]
  (let [cfg (configs mode)
        t0 (System/nanoTime)
        part2 (ev/cached (:part2 cfg))
        pools (split-pools part2 :split)
        tasks (for [[ai arm] (map-indexed vector arms) rep (range (:replicates cfg))]
                [arm rep (+ 2026700 (* 100 rep) ai)])
        runs (vec (pmap (fn [[arm rep seed]] (run-control-arm arm cfg seed (get pools rep))) tasks))
        old (filter #(#{:control :split :fixed-late} (:arm %)) (:runs part2))
        result {:config (dissoc cfg :out :part2)
                :runs (mapv #(dissoc % :final) runs)
                :finals (into {} (for [[arm rs] (group-by :arm runs)]
                                   [arm (vec (for [r rs] (mapv :fit (:final r))))]))
                :first-hits (into {} (for [[arm rs] (group-by :arm runs)]
                                       [arm (vec (for [r rs] (mapv :first-hit (:final r))))]))
                :conservation (merge (conservation runs) (conservation old))
                :seconds (/ (- (System/nanoTime) t0) 1e9)}]
    (io/make-parents (:out cfg))
    (spit (:out cfg) (with-out-str (pp/pprint result)))
    (select-keys result [:seconds])))

(defn -main [& [mode]]
  (println (run-experiment! (keyword (or mode "dev"))))
  (shutdown-agents))
