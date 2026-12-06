(ns ruliobiology.render
  "Renders the Clay notebook to posts/02-exact-lifetime without opening a browser.
  clojure -M:dev -m ruliobiology.render"
  (:require [scicloj.clay.v2.api :as clay]
            [wolframite.core :as wl]))

(defn -main [& _]
  (clay/make! {:source-path "notebooks/exact_lifetime.clj"
               :base-target-path "posts/02-exact-lifetime"
               :format [:html]
               :run-quarto false
               :show false
               :browse false})
  (wl/stop!)
  (shutdown-agents)
  (System/exit 0))
