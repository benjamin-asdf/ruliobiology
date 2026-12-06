(ns ruliobiology.exact-lifetime
  "Can adaptive evolution hit an exact lifetime? Runs ExactTargetRun from
  wl/Ruliobiology.wl through Wolframite and caches the results as EDN.

  Final run (about 1 min):  clojure -M:dev -m ruliobiology.exact-lifetime final
  Dev run (under 1 s):      clojure -M:dev -m ruliobiology.exact-lifetime dev"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [wolframite.core :as wl]))

(def package-path (.getAbsolutePath (io/file "wl/Ruliobiology.wl")))

(def configs
  {:dev {:targets [50] :runs 2 :steps 300 :kernels 0 :out "out/exact-lifetime-dev.edn"}
   :final {:targets [10 20 30 50 75 100] :runs 32 :steps 3000 :kernels 8
           :out "out/exact-lifetime.edn"}})

(defn kernel!
  "Starts the kernel once and loads the package, in subkernels too when asked."
  [kernels]
  (wl/start!)
  (wl/eval (str "Get[\"" package-path "\"]"))
  (when (pos? kernels)
    (wl/eval (str "If[$KernelCount == 0, LaunchKernels[" kernels "]];"
                  "ParallelEvaluate[Get[\"" package-path "\"]];")))
  :ready)

(defn runs
  "One map per adaptive run: target, hit-step (nil if never hit), lifetime, outcomes."
  [{:keys [targets runs steps kernels]}]
  (let [table (if (pos? kernels) "ParallelTable" "Table")
        expr (format "SeedRandom[2026]; %s[ExactTargetRun[3, 1, t, %d], {t, {%s}}, {%d}]"
                     table steps (apply str (interpose ", " targets)) runs)]
    (for [run (apply concat (wl/eval expr))]
      {:target (get run "target")
       :hit-step (get run "hitStep")
       :lifetime (let [l (get run "lifetime")] (if (number? l) l :infinite))
       :outcomes (vec (get run "outcomes"))})))

(defn run-experiment!
  [mode]
  (let [cfg (configs mode)
        _ (kernel! (:kernels cfg))
        t0 (System/nanoTime)
        result {:config (dissoc cfg :out)
                :runs (vec (runs cfg))
                :seconds (/ (- (System/nanoTime) t0) 1e9)}]
    (io/make-parents (:out cfg))
    (spit (:out cfg) (with-out-str (pp/pprint result)))
    (select-keys result [:seconds])))

(defn cached [path] (edn/read-string (slurp path)))

(defn -main [& [mode]]
  (println (run-experiment! (keyword (or mode "dev"))))
  (wl/stop!)
  (shutdown-agents))
