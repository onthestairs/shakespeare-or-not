# Compute each term's weight from the reference corpus, before any play is
# searched.
#
# The reference corpus is every EEBO-TCP Phase I text whose source date falls
# from 1580 to 1642, except plays: a text is left out if it has a speech
# marked as such (an <SP> element), or if it is in the stylometry study's
# plays.tsv. For each term, df is the number of reference texts with at least
# one match (as terms.janet matches), N the number of reference texts, and
# the weight ln((N + 1) / (df + 1)).
#
# Writes:
#   reference.tsv  the reference texts: id and year
#   weights.tsv    term, df and weight, in the order of terms.tsv; the first
#                  line after the header gives N
#
#   janet research/legal-vocabulary/weights.janet   (from the project root)

(import ../ever-living/extract :as eebo)
(import ../ever-living/summarise :as ev)
(import ./terms :as t)

(def corpus "corpora/eebo-tcp1")
(def dir "research/legal-vocabulary")
(def first-year 1580)
(def last-year 1642)

(defn- file-id [path]
  (def base (string/slice path (+ 1 (last (string/find-all "/" path)))))
  (string/slice base 0 (string/find "." base)))

(defn- has-speech? [s]
  (var found false)
  (var at 0)
  (while (and (not found) at)
    (if-let [i (string/find "<SP" s at)]
      (let [c (get s (+ i 3))]
        (if (or (= c (chr ">")) (= c (chr " "))) (set found true) (set at (+ i 3))))
      (set at nil)))
  found)

(defn main [& _]
  (def [rows index] (t/load-terms))
  (def plays (tabseq [r :in (ev/read-tsv "research/stylometry/plays.tsv")]
               (first (string/split "#" (r :unit))) true))
  (def df @{})
  (def ref @[])
  (var seen 0)
  (var no-year 0) (var out-of-range 0) (var with-speech 0) (var in-plays 0)
  (each path (eebo/xml-files corpus)
    (++ seen)
    (def raw (slurp path))
    (def year ((eebo/header raw) :year))
    (def id (file-id path))
    (cond
      (nil? year) (++ no-year)
      (or (< year first-year) (> year last-year)) (++ out-of-range)
      (plays id) (++ in-plays)
      (has-speech? raw) (++ with-speech)
      (do
        (array/push ref [id year])
        (def body (string/slice raw (or (string/find "</HEADER>" raw) 0)))
        (each term (distinct (map |($ 1) (t/matches index (t/normalise body))))
          (put df term (+ 1 (get df term 0))))))
    (when (zero? (% seen 1000))
      (print seen " texts read, " (length ref) " in the reference corpus")
      (flush)))
  (def n (length ref))
  (spit (string dir "/reference.tsv")
        (string "id\tyear\n" (string/join (map |(string ($ 0) "\t" ($ 1)) ref) "\n") "\n"))
  (spit (string dir "/weights.tsv")
        (string "term\tdf\tweight\n"
                (string/format "N\t%d\t\n" n)
                (string/join (seq [r :in rows :let [d (get df (r :term) 0)]]
                               (string/format "%s\t%d\t%.6f" (r :term) d (math/log (/ (+ n 1) (+ d 1))))) "\n")
                "\n"))
  (printf "%d texts: %d with no date, %d outside %d-%d, %d in plays.tsv, %d with speeches"
          seen no-year out-of-range first-year last-year in-plays with-speech)
  (printf "N = %d reference texts -> %s/weights.tsv" n dir))
