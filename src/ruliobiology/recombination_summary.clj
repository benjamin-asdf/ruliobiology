(ns ruliobiology.recombination-summary
  "Measures over the cached recombination experiment, shared by the notebook and
  by a console summary.
  clojure -M:dev -m ruliobiology.recombination-summary out/recombination.edn"
  (:require [clojure.pprint :as pp]
            [ruliobiology.recombination :as rc]))

(def outcomes
  "A child's lifetime against its two parents."
  [:above :equal-best :between :below :immortal])

(defn outcome [^long la ^long lb ^long l]
  (let [hi (max la lb) lo (min la lb)]
    (cond (neg? l) :immortal
          (> l hi) :above
          (= l hi) :equal-best
          (>= l lo) :between
          :else :below)))

(defn fit [result i] (long (:fit (nth (:parents result) i))))

(defn outcome-row [result row]
  (mapv (fn [[i j] l] (outcome (fit result i) (fit result j) l)) (:pairs result) row))

(defn share [pred xs]
  (if (seq xs) (/ (double (count (filter pred xs))) (count xs)) 0.0))

(defn gain
  "Share of pairs (those at the given indices, default all) whose child
  outlives both parents."
  ([result row] (share #{:above} (outcome-row result row)))
  ([result row indices] (let [o (outcome-row result row)] (share #{:above} (map o indices)))))

(defn outcome-shares [result rows]
  (let [os (mapcat #(outcome-row result %) rows)]
    (into {} (for [o outcomes] [o (share #{o} os)]))))

(defn related? [result [i j]]
  (= (:family (nth (:parents result) i)) (:family (nth (:parents result) j))))

(defn pair-indices [result pred]
  (vec (keep-indexed (fn [p pair] (when (pred pair) p)) (:pairs result))))

(defn hamming [result [i j]]
  (count (filter false? (map = (:rule (nth (:parents result) i)) (:rule (nth (:parents result) j))))))

(defn family-rows
  "[[scheme row gain] ...] of one scheme family, best first."
  [result family]
  (->> (map vector (:schemes result) (:lifetimes result))
       (filter #(= family (ffirst %)))
       (map (fn [[s row]] [s row (gain result row)]))
       (sort-by #(- (double (nth % 2))))
       vec))

(defn gain-crosses
  "Where a family's gains happen: [{:recipient lifetime :donor lifetime
  :siblings? bool :events n} ...], most events first. One event = one scheme
  giving a child that outlives both parents in one cross."
  [result family]
  (->> (for [[scheme row] (map vector (:schemes result) (:lifetimes result))
             :when (= family (first scheme))
             [p l] (map-indexed vector row)
             :let [[i j :as pair] (nth (:pairs result) p)]
             :when (> (long l) (max (fit result i) (fit result j)))]
         {:recipient (fit result i) :donor (fit result j) :siblings? (related? result pair)})
       frequencies
       (map (fn [[cross n]] (assoc cross :events n)))
       (sort-by (comp - :events))
       vec))

(defn mutation-gain
  "Share of point mutants of the better parent of each pair that outlive it,
  averaged over pairs: one mutation attempt on the same footing as one child."
  [result]
  (let [rate (fn [i] (let [c (nth (:mutation result) i)]
                       (/ (double (:gain c 0)) (reduce + (vals c)))))]
    (/ (reduce + (map (fn [[i j]] (rate (if (>= (fit result i) (fit result j)) i j))) (:pairs result)))
       (count (:pairs result)))))

(defn mean [xs] (if (seq xs) (/ (reduce + xs) (double (count xs))) 0.0))

(defn row-gain [result rows] (mean (map #(gain result %) rows)))

(defn changed-cases
  "Mean number of cases in which the child differs from the recipient A."
  [result scheme]
  (mean (for [[i j] (:pairs result)
              :let [a (nth (:parents result) i) b (nth (:parents result) j)]]
          (count (filter false? (map = (:rule a) (rc/child scheme a b)))))))

(defn neutral-usage-schemes
  "Usage schemes whose child has exactly the recipient's lifetime in every pair."
  [result]
  (vec (for [[s row] (map vector (:schemes result) (:lifetimes result))
             :when (and (= :usage (first s))
                        (every? true? (map (fn [[i _] l] (= l (fit result i))) (:pairs result) row)))]
         (second s))))

(defn quantile [xs q]
  (when (seq xs)
    (let [v (vec (sort xs))] (nth v (min (dec (count v)) (int (* q (count v))))))))

(defn arm-runs [result arm] (filter #(= arm (:arm %)) (:runs result)))

(defn arm-finals [result arm] (mapcat #(map :fit (:final %)) (arm-runs result arm)))

(defn arm-tally [result arm]
  (apply merge-with (partial merge-with +) (map :tally (arm-runs result arm))))

(def arms [:mutation :clone :uniform :merge :best-cut :best-dominance :best-usage])

(defn loaded
  "The enumeration cache merged with the evolution cache."
  [path evolution-path]
  (merge (rc/cached path) (rc/cached evolution-path)))

(defn scheme-table
  "Per scheme: gain rate, share of children the recipient would keep (dies, and
  lives at least as long as A), share that never dies, and the mean number of
  cases in which the child differs from A."
  [result]
  (->> (map vector (:schemes result) (:lifetimes result))
       (partition-all 64)
       (pmap (fn [chunk]
               (mapv (fn [[scheme row]]
                       {:scheme scheme
                        :gain (gain result row)
                        :kept (share true? (map (fn [[i _] l] (>= (long l) (fit result i))) (:pairs result) row))
                        :immortal (share neg? row)
                        :changed (changed-cases result scheme)})
                     chunk)))
       (apply concat)
       vec))

(defn summary [result]
  (let [related (pair-indices result #(related? result %))
        unrelated (pair-indices result #(not (related? result %)))]
    {:seconds (:seconds result)
     :parents (mapv (juxt :family :fit #(count (remove zero? (:usage %)))) (:parents result))
     :hamming {:related (mean (map #(hamming result (nth (:pairs result) %)) related))
               :unrelated (mean (map #(hamming result (nth (:pairs result) %)) unrelated))}
     :families
     (into {} (for [family [:cut :dominance :usage]
                    :let [rows (family-rows result family)
                          gains (map #(nth % 2) rows)]]
                [family {:schemes (count rows)
                         :with-gain (count (filter pos? gains))
                         :median-gain (quantile gains 0.5)
                         :mean-gain (mean gains)
                         :top (mapv (fn [[s row g]] [s g (gain result row related) (gain result row unrelated)]) (take 8 rows))
                         :top-changed (changed-cases result (ffirst rows))
                         :top-outcomes (outcome-shares result [(second (first rows))])
                         :all-outcomes (outcome-shares result (map second rows))}]))
     :uniform {:gain (row-gain result (:uniform result))
               :related (mean (map #(gain result % related) (:uniform result)))
               :unrelated (mean (map #(gain result % unrelated) (:uniform result)))
               :outcomes (outcome-shares result (:uniform result))}
     :mutation-gain (mutation-gain result)
     :mutation-counts (apply merge-with + (:mutation result))
     :shuffle-control (into {} (for [[s rows] (:shuffle-control result)] [s (row-gain result rows)]))
     :neutral-usage (neutral-usage-schemes result)
     :merge (let [row (nth (:lifetimes result) (.indexOf ^java.util.List (:schemes result) rc/merge-scheme))]
              (outcome-shares result [row]))
     :evolution (into {} (for [arm arms :let [fits (arm-finals result arm)]]
                           [arm {:scheme (:scheme (first (arm-runs result arm)))
                                 :q25 (quantile fits 0.25) :median (quantile fits 0.5)
                                 :q75 (quantile fits 0.75) :max (apply max fits)
                                 :replicate-medians (mapv #(quantile (map :fit (:final %)) 0.5) (arm-runs result arm))
                                 :tally (arm-tally result arm)}]))}))

(defn -main [& [path evolution-path]]
  (pp/pprint (if (= path "complete")
               ((resolve 'ruliobiology.recombination-summary/complete-summary) (rc/cached evolution-path))
               (summary (loaded (or path "out/recombination-dev.edn")
                                (or evolution-path "out/recombination-evolution-dev.edn")))))
  (shutdown-agents))

;; ## The complete tables (ruliobiology.recombination-complete)

(defn pair-stats
  "One cousin pair's complete table in numbers."
  [{:keys [family founder a b diff lifetimes from-a from-b]}]
  (let [la (long (:fit a)) lb (long (:fit b))
        os (map #(outcome la lb %) lifetimes)]
    (merge {:family family :founder (:fit founder) :a la :b lb
            :from-a from-a :from-b from-b :d (count diff) :children (count lifetimes)}
           (when lifetimes
             {:gains (count (filter #{:above} os))
              :best (apply max lifetimes)
              :shares (into {} (for [o outcomes] [o (share #{o} os)]))}))))

(defn tabled [complete] (filter :lifetimes (:cousins complete)))

(defn pooled-shares
  "Outcome shares with every pair weighted equally."
  [complete]
  (let [stats (map pair-stats (tabled complete))]
    (into {} (for [o outcomes] [o (mean (map #(get-in % [:shares o]) stats))]))))

(defn donor-share-curve
  "Gain share and never-dies share against the share of differing cases taken
  from the other parent, in `bins` bins, pairs weighted equally."
  [complete bins]
  (let [per-pair
        (for [{:keys [a b diff lifetimes]} (tabled complete)
              :let [d (count diff) hi (max (long (:fit a)) (long (:fit b)))]]
          (->> (map-indexed vector lifetimes)
               (group-by (fn [[mask _]] (min (dec bins) (int (* bins (/ (double (Long/bitCount (long mask))) d))))))
               (into {} (map (fn [[bin xs]]
                               [bin {:gain (share #(> (long (second %)) hi) xs)
                                     :immortal (share #(neg? (long (second %))) xs)}])))))]
    (vec (for [bin (range bins)
               :let [rows (keep #(get % bin) per-pair)]]
           {:bin bin :gain (mean (map :gain rows)) :immortal (mean (map :immortal rows))}))))

(defn cross-counts
  "Number of cousin crosses in the even and the odd families."
  [complete]
  (let [families (map :family (tabled complete))]
    {:even (* 2 (count (filter even? families))) :odd (* 2 (count (filter odd? families)))}))

(defn chance
  "What a uniformly random mask achieves per cross: expected gain rate and kept rate."
  [complete]
  (let [rows (for [{:keys [a b lifetimes]} (tabled complete)
                   :let [la (long (:fit a)) lb (long (:fit b)) hi (max la lb)]]
               {:gain (share #(> (long %) hi) lifetimes)
                :kept (mean [(share #(>= (long %) la) lifetimes) (share #(>= (long %) lb) lifetimes)])})]
    {:gain (mean (map :gain rows)) :kept (mean (map :kept rows))
     :pairs-with-gain (count (filter #(pos? (double (:gain %))) rows)) :pairs (count rows)}))

(defn class-stats
  "A class of schemes scored on the cousin crosses. scores: one
  [gains-even gains-odd kept-even kept-odd] per scheme. Reports the class size,
  its mean and best gain rate, and a split test: the scheme that is best on the
  even families, scored on the odd ones, and the reverse."
  [complete scores]
  (let [{:keys [even odd]} (cross-counts complete)
        total (+ even odd)
        gains (fn [[g0 g1 _ _]] (+ (long g0) (long g1)))
        best-by (fn [g k] (apply max-key (fn [s] (+ (* 1000.0 (double (nth s g))) (double (nth s k)))) scores))
        best-even (best-by 0 2)
        best-odd (best-by 1 3)]
    {:schemes (count scores)
     :mean-gain (/ (mean (map gains scores)) total)
     :best-gain (/ (double (apply max (map gains scores))) total)
     :mean-kept (/ (mean (map (fn [[_ _ k0 k1]] (+ (long k0) (long k1))) scores)) total)
     :picked-on-even {:train (/ (double (nth best-even 0)) even) :test (/ (double (nth best-even 1)) odd)}
     :picked-on-odd {:train (/ (double (nth best-odd 1)) odd) :test (/ (double (nth best-odd 0)) even)}}))

(defn scheme-family-scores
  "The cut, dominance and usage schemes' scores on the cousin crosses, by family."
  [complete]
  (group-by first (map (fn [[family] score] [family score]) rc/schemes (:scheme-scores complete))))

(defn complete-summary [complete]
  {:seconds (:complete-seconds complete)
   :pairs (mapv #(dissoc (pair-stats %) :shares) (:cousins complete))
   :pooled (pooled-shares complete)
   :chance (chance complete)
   :crosses (cross-counts complete)
   :machines (into (sorted-map) (for [[k scores] (:machine-scores complete)] [k (class-stats complete scores)]))
   :families (into {} (for [[family rows] (scheme-family-scores complete)]
                        [family (class-stats complete (map second rows))]))
   :curve (donor-share-curve complete 5)})
