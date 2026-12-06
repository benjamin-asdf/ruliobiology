(ns ruliobiology.fold-code
  "Post-processes a rendered Clay page: every source code block becomes a
  collapsed <details>, its summary showing the first line of the code.
  clojure -M -m ruliobiology.fold-code posts/03-evolvability-1/evolvability_1.html"
  (:require [clojure.string :as str]))

(def style
  "<style>
details.code-fold > summary {cursor: pointer; font-family: var(--bs-font-monospace, monospace);
  font-size: .85em; color: #6c757d; padding: .2em .5em; background: #f8f9fa; border-radius: 4px;
  white-space: nowrap; overflow: hidden; text-overflow: ellipsis;}
details.code-fold[open] > summary {color: #adb5bd;}
details.code-fold > pre {margin-top: .3em;}
</style>")

(def source-block
  #"(?s)<pre><code class=\"([^\"]*source-clojure[^\"]*)\">(.*?)</code></pre>")

(defn summary-line
  "First non-blank line of the escaped code, with a trailing ellipsis when there is more."
  [code]
  (let [lines (remove str/blank? (str/split-lines code))]
    (str (first lines) (when (next lines) " …"))))

(defn folded
  "html with every source block wrapped in a collapsed <details>. Idempotent."
  [html]
  (if (str/includes? html "details class=\"code-fold\"")
    html
    (-> html
        (str/replace source-block
                     (fn [[_ cls code]]
                       (str "<details class=\"code-fold\"><summary>"
                            (summary-line code)
                            "</summary><pre><code class=\"" cls "\">" code
                            "</code></pre></details>")))
        (str/replace-first "</head>" (str style "</head>")))))

(defn fold-file! [path]
  (spit path (folded (slurp path))))

(defn -main [& paths]
  (run! fold-file! paths))
