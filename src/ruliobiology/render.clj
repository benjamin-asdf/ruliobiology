(ns ruliobiology.render
  "Renders a Clay notebook to its post directory without opening a browser.
  clojure -M:dev -m ruliobiology.render              ;; post 2
  clojure -M:dev -m ruliobiology.render evolvability-1   ;; or evolvability-0 (overview)"
  (:require [scicloj.clay.v2.api :as clay]
            [wolframite.core :as wl]
            [ruliobiology.fold-code :as fold-code]
            [ruliobiology.slim :as slim]
            [clojure.string :as str]))

(def posts
  {"exact-lifetime" {:source-path "notebooks/exact_lifetime.clj"
                     :base-target-path "posts/02-exact-lifetime"}
   "evolvability-0" {:source-path "notebooks/evolvability_0.clj"
                     :base-target-path "posts/03-evolvability-0"}
   "evolvability-1" {:source-path "notebooks/evolvability_1.clj"
                     :base-target-path "posts/03-evolvability-1"}
   "evolvability-2" {:source-path "notebooks/evolvability_2.clj"
                     :base-target-path "posts/03-evolvability-2"}
   "recombination" {:source-path "notebooks/recombination.clj"
                    :base-target-path "posts/04-recombination-schemes"}})

(defn html-path [{:keys [source-path base-target-path]}]
  (str base-target-path "/"
       (-> source-path (str/replace #"^.*/" "") (str/replace #"\.clj$" ".html"))))

(defn -main [& [post]]
  (let [spec (posts (or post "exact-lifetime"))]
    (clay/make! (merge spec
                       {:format [:html]
                        :run-quarto false
                        :show false
                        :browse false}))
    (fold-code/fold-file! (html-path spec))
    (slim/slim-file! (html-path spec)))
  (wl/stop!)
  (shutdown-agents)
  (System/exit 0))
