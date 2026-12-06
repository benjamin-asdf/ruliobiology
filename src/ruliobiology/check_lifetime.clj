(ns ruliobiology.check-lifetime
  "Cross-checks the Clojure lifetime against Lifetime in wl/Ruliobiology.wl on
  random symmetric 5-color rules and on evolved ones.
  clojure -M:dev -m ruliobiology.check-lifetime"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [ruliobiology.evolvability :as ev]
            [wolframite.core :as wl])
  (:import (java.util SplittableRandom)))

(defn wl-lifetime [rule cap]
  (let [l (wl/eval (format "Lifetime[{%s}, 5, 1, %d]" (str/join "," (vec (ev/table rule))) cap))]
    (if (number? l) l -1)))

(defn sample-rules
  "Random rules plus rules met along a short control run, which reach long lifetimes."
  [n]
  (let [rng (SplittableRandom. 7)
        random (repeatedly n #(vec (repeatedly ev/n-free (fn [] (.nextInt rng 5)))))
        evolved (map :rule (:final (ev/run-lineages :control {:n n :steps 400 :cap 1000 :every 400} 11)))]
    (concat random evolved)))

(defn -main [& _]
  (wl/start!)
  (wl/eval (str "Get[\"" (.getAbsolutePath (io/file "wl/Ruliobiology.wl")) "\"]"))
  (let [cap 1000
        rows (for [r (sample-rules 100)] [(ev/lifetime r cap) (wl-lifetime r cap)])
        bad (remove (fn [[a b]] (= a b)) rows)]
    (println {:checked (count rows) :mismatches (count bad) :first-bad (take 5 bad)
              :finite (count (filter #(pos? (long (first %))) rows))
              :max (apply max (map first rows))}))
  (wl/stop!)
  (shutdown-agents)
  (System/exit 0))
