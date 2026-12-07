(ns ruliobiology.slim
  "Post-processes a rendered Clay page for load time. Idempotent.
  - drops the inline Bootstrap 5.3.1 sheet (Bootswatch Cosmo already contains Bootstrap)
    and its render-blocking Fira Code @import
  - replaces the inline Cosmo sheet with a CDN link, cached across posts
  - drops jQuery and jQuery UI (nothing on these pages uses them)
  - drops KaTeX on pages without math
  - writes data-URI images to <page>_files/inline-<hash>.<ext>, so they cache and lazy-load
  - lazy-loads every image after the first <h2>
  clojure -M -m ruliobiology.slim posts/03-evolvability-2/evolvability_2.html"
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.security MessageDigest)
           (java.util Base64)))

(def cosmo-link
  "Cosmo from the CDN, plus the few rules Clay's own Bootstrap sheet added on top
  (bold headings, rule under h2, grey inline code)."
  (str "<link rel=\"stylesheet\" href=\"https://cdn.jsdelivr.net/npm/bootswatch@5.3.3/dist/cosmo/bootstrap.min.css\">"
       "<style>h1,h2,h3,h4{font-weight:700;color:#343a40}"
       "h1{font-size:1.9rem;margin:.6rem 0 1rem}"
       "h2{font-size:1.55rem;border-bottom:1px solid #dee2e6;padding-bottom:.4rem;margin:2rem 0 1rem}"
       ":not(pre)>code{background:#f1f3f5;padding:.1em .35em;border-radius:4px}</style>"))

(defn without-style-containing
  "html without the inline <style> blocks whose text contains marker."
  [html marker replacement]
  (str/replace html #"(?s)<style[^>]*>(.*?)</style>"
               (fn [[block body]] (if (str/includes? body marker) replacement block))))

(defn without-script [html src-fragment]
  (str/replace html (re-pattern (str "<script src=\"[^\"]*" (java.util.regex.Pattern/quote src-fragment)
                                     "[^\"]*\"[^>]*></script>"))
               ""))

(defn without-katex [html]
  (if (str/includes? html "class=\"math")
    html
    (-> html
        (without-script "katex")
        (str/replace #"<link[^>]*katex[^>]*>" ""))))

(defn sha8 [^bytes bs]
  (->> (.digest (MessageDigest/getInstance "SHA-256") bs)
       (take 4) (map #(format "%02x" %)) (apply str)))

(defn with-image-files
  "html with data-URI image sources replaced by files written next to the page."
  [html page-path]
  (let [page (io/file page-path)
        dir-name (str (str/replace (.getName page) #"\.html$" "") "_files")
        dir (io/file (.getParentFile page) dir-name)]
    (str/replace html #"src=\"data:image/(png|jpeg|gif|webp);base64,([A-Za-z0-9+/=]+)\""
                 (fn [[_ ext b64]]
                   (let [bs (.decode (Base64/getDecoder) ^String b64)
                         name (str "inline-" (sha8 bs) "." ext)
                         f (io/file dir name)]
                     (io/make-parents f)
                     (when-not (.exists f) (io/copy bs f))
                     (str "src=\"" dir-name "/" name "\""))))))

(defn with-lazy-images
  "Adds loading=lazy to every <img> after the first <h2>; images above it load eagerly."
  [html]
  (let [i (or (str/index-of html "<h2") (count html))]
    (str (subs html 0 i)
         (str/replace (subs html i) #"<img(?![^>]*\sloading=)"
                      "<img loading=\"lazy\" decoding=\"async\""))))

(defn slimmed [html page-path]
  (-> html
      (without-style-containing "v5.3.1 (https://getbootstrap" "")
      (without-style-containing "Bootswatch v5.3.3" cosmo-link)
      (without-script "jquery-ui")
      (without-script "jquery-3")
      without-katex
      (with-image-files page-path)
      with-lazy-images))

(defn remove-orphan-images!
  "Deletes inline-*.<ext> files next to the page that the page no longer references."
  [html page-path]
  (let [page (io/file page-path)
        dir (io/file (.getParentFile page) (str (str/replace (.getName page) #"\.html$" "") "_files"))]
    (doseq [^java.io.File f (.listFiles dir)
            :when (and (str/starts-with? (.getName f) "inline-")
                       (not (str/includes? html (.getName f))))]
      (.delete f))))

(defn slim-file! [path]
  (let [before (.length (io/file path))
        html (slimmed (slurp path) path)]
    (spit path html)
    (remove-orphan-images! html path)
    {:path path :kb-before (quot before 1024) :kb-after (quot (.length (io/file path)) 1024)}))

(defn -main [& paths]
  (run! (comp println slim-file!) paths))
