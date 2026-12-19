# Find the EEBO-TCP Phase I texts in English dated 1580-1639, put them in a
# random order fixed by the registered seed (1609), and write the first 400
# to sample.tsv with each text's title page, signatures and catalogue
# details, for the analyst to code.
#
#   janet research/pseudonyms/sample.janet [corpus-dir]   (from the project root)

(import ../ever-living/extract :as eebo)

(def corpus "corpora/eebo-tcp1")
(def dir "research/pseudonyms")
(def first-year 1580)
(def last-year 1639)
(def seed 1609)
(def sample-size 400)
(def title-page-words 150)
(def max-signed 8)

(defn- tag-content
  "Content of the first <TAG>...</TAG> in s, case-insensitively, or nil."
  [s tag]
  (def u (string/ascii-upper s))
  (when-let [i (string/find (string "<" tag) u)
             j (string/find ">" s i)
             k (string/find (string "</" tag ">") u j)]
    (string/slice s (+ j 1) k)))

(defn- all-contents
  "Contents of every <TAG>...</TAG> in s."
  [s tag]
  (def u (string/ascii-upper s))
  (def out @[])
  (var at 0)
  (while (def i (string/find (string "<" tag ">") u at))
    (def j (+ i (length tag) 2))
    (def k (or (string/find (string "</" tag ">") u j) (length s)))
    (array/push out (string/slice s j k))
    (set at k))
  out)

(defn- title-page
  "Plain text of the first title-page division, or nil."
  [text]
  (def u (string/ascii-upper text))
  (when-let [i (string/find "TYPE=\"TITLE PAGE\"" u)
             j (string/find ">" text i)
             k (string/find "</DIV" u j)]
    (eebo/plain (string/slice text (+ j 1) k))))

(defn- first-words [s n]
  (def ws (string/split " " s))
  (string/join (array/slice ws 0 (min n (length ws))) " "))

(defn- tsv-safe [s] (string/replace-all "\t" " " (string/replace-all "\n" " " s)))

(defn- record [path raw]
  (def src (or (tag-content raw "SOURCEDESC") ""))
  (def {:title title :year year} (eebo/header raw))
  (def lang (eebo/plain (or (tag-content raw "LANGUAGE") "")))
  (def text (let [i (string/find "<TEXT" (string/ascii-upper raw))] (if i (string/slice raw i) "")))
  (def tp (title-page text))
  {:id (string/slice path (+ 1 (last (string/find-all "/" path))) (string/find "." path (last (string/find-all "/" path))))
   :year year
   :lang lang
   :author (eebo/plain (string/join (all-contents src "AUTHOR") "; "))
   :notes (eebo/plain (string/join (all-contents src "NOTE") " | "))
   :title (eebo/short-title title)
   :title-page (if tp (first-words tp title-page-words) "")
   :has-title-page (if tp "yes" "no")
   :signed (string/join (map eebo/plain (array/slice (all-contents text "SIGNED") 0
                                                       (min max-signed (length (all-contents text "SIGNED")))))
                        " | ")})

(defn main [_ &opt corpus-dir]
  (def files (eebo/xml-files (or corpus-dir corpus)))
  (when (empty? files) (error "no XML files: run nu research/fetch-eebo-tcp1.nu first"))
  (def population
    (seq [f :in files
          :let [r (record f (slurp f))]
          :when (r :year)
          :when (<= first-year (r :year) last-year)
          :when (string/has-prefix? "eng" (r :lang))]
      r))
  # Sort by id first, so that the order does not depend on the directory layout.
  (sort-by |($ :id) population)
  (def rng (math/rng seed))
  # Fisher-Yates.
  (loop [i :down-to [(- (length population) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (population i))
    (put population i (population j))
    (put population j t))
  (def sample (array/slice population 0 (min sample-size (length population))))
  (def cols [:id :year :author :title :notes :has-title-page :title-page :signed])
  (spit (string dir "/sample.tsv")
        (string (string/join (map string cols) "\t") "\n"
                (string/join (seq [r :in sample] (string/join (seq [c :in cols] (tsv-safe (string (r c)))) "\t")) "\n")
                "\n"))
  (print (string/format "population: %d texts in English dated %d-%d; wrote %d to %s/sample.tsv"
                        (length population) first-year last-year (length sample) dir)))
