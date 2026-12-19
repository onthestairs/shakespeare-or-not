# Find Greece named within twelve words of Rome in EEBO-TCP Phase I texts
# dated 1590-1650, and in texts by Jonson at any date, with forty words of
# context either side. Writes matches.tsv. Also finds "insolent" within three
# words of Greece in texts dated 1640 or earlier, and writes insolent.tsv.
#
#   janet research/greece-rome/extract.janet [corpus-dir]   (from the project root)
#
# Words are normalised as in the Promus study (see research/promus/extract.janet).

(import ../ever-living/extract :as eebo)
(import ../promus/extract :as promus)

(def corpus "corpora/eebo-tcp1")
(def dir "research/greece-rome")
(def first-year 1590)
(def last-year 1650)
(def insolent-last-year 1640)
(def span 12)
(def insolent-span 3)
(def reach 40)

(def- greece (tabseq [w :in ["greec" "grec" "greic" "grecia" "graecia" "graeciam" "graecias"]] w true))
(def- rome (tabseq [w :in ["rom" "roma" "romam"]] w true))

(defn- tag-content [s tag]
  (def u (string/ascii-upper s))
  (when-let [i (string/find (string "<" tag) u)
             j (string/find ">" s i)
             k (string/find (string "</" tag ">") u j)]
    (string/slice s (+ j 1) k)))

(defn- author [raw]
  (eebo/plain (or (tag-content (or (tag-content raw "SOURCEDESC") "") "AUTHOR") "")))

(defn- jonson? [who] (truthy? (string/find "jonson, ben" (string/ascii-lower who))))

(defn- pair-matches
  "Spans [i j] where a word for Greece and a word for Rome stand within span
  words of each other, in either order, not overlapping."
  [toks]
  (def out @[])
  (var i 0)
  (while (< i (length toks))
    (def t (toks i))
    (def other (cond (greece t) rome (rome t) greece))
    (def j (when other
             (find |(other (toks $)) (range (+ i 1) (min (length toks) (+ i span 1))))))
    (if j
      (do (array/push out [i j]) (set i (+ j 1)))
      (++ i)))
  out)

(defn- insolent-matches [toks]
  (seq [i :range [0 (length toks)]
        :when (string/has-prefix? "insolent" (toks i))
        :when (some |(greece (get toks $ ""))
                    (range (max 0 (- i insolent-span)) (min (length toks) (+ i insolent-span 1))))]
    [i i]))

(defn- row [id text year who title words [i j] & extra]
  (string/join
    (map |(string/replace-all "\t" " " $)
         [id text (string year) who (eebo/short-title title) ;extra
          (string/join (array/slice words i (+ j 1)) " ")
          (string/join (array/slice words (max 0 (- i reach)) i) " ")
          (string/join (array/slice words (+ j 1) (min (length words) (+ j 1 reach))) " ")])
    "\t"))

(defn main [_ &opt dir-in]
  (def out @"id\ttext\tyear\tauthor\ttitle\tjonson\tmatch\tbefore\tafter\n")
  (def ins @"id\ttext\tyear\tauthor\ttitle\tmatch\tbefore\tafter\n")
  (var n-match 0)
  (var n-ins 0)
  (var searched 0)
  (def files (eebo/xml-files (or dir-in corpus)))
  (when (empty? files) (error "no XML files: run nu research/fetch-eebo-tcp1.nu first"))
  (eachp [n path] files
    (def raw (slurp path))
    (def {:title title :year year} (eebo/header raw))
    (def who (author raw))
    (def j? (jonson? who))
    (def main? (and year (or j? (<= first-year year last-year))))
    (def ins? (and year (<= year insolent-last-year)))
    (when (or main? ins?)
      (++ searched)
      (def body-start (or (first (peg/find-all ~(* "<TEXT" (set "> ")) raw)) 0))
      (def words (filter |(not (empty? $))
                         (mapcat |(string/split "-" $) (string/split " " (eebo/plain (string/slice raw body-start))))))
      (def toks (map promus/normalise words))
      (def id (first (string/split "." (last (string/split "/" path)))))
      (when main?
        (each m (pair-matches toks)
          (buffer/push out (row (string "m" (++ n-match)) id year who title words m (if j? "yes" "no")) "\n")))
      (when ins?
        (each m (insolent-matches toks)
          (buffer/push ins (row (string "i" (++ n-ins)) id year who title words m) "\n"))))
    (when (= 0 (mod (+ n 1) 5000))
      (eprint (+ n 1) "/" (length files) " files, " searched " searched")))
  (spit (string dir "/matches.tsv") out)
  (spit (string dir "/insolent.tsv") ins)
  (print (length files) " files; " searched " searched; " n-match " Greece–Rome matches; "
         n-ins " insolent–Greece matches"))
