# Find Terence in EEBO-TCP Phase I texts dated 1570-1650, with forty words of
# context either side, in three searches (see STUDY.txt):
#
#   s1.tsv  comparisons: a Terence word with a marker of comparison within
#           two words, or followed directly by "of"
#   s2.tsv  the story: a Terence word within fifty words of Scipio or Laelius
#   s3.tsv  every Terence word
#
#   janet research/terence/extract.janet [corpus-dir]   (from the project root)
#
# Words are normalised as in the Promus study (see research/promus/extract.janet).

(import ../ever-living/extract :as eebo)
(import ../promus/extract :as promus)

(def corpus "corpora/eebo-tcp1")
(def dir "research/terence")
(def first-year 1570)
(def last-year 1650)
(def near 2)
(def story-span 50)
(def reach 40)

(defn- set-of [ws] (tabseq [w :in ws] w true))
(def- terence (set-of ["terenc" "terens" "terences" "terentius" "terenti" "terentii" "terentio" "terentium"]))
(def- varro (set-of ["uarro" "uarron" "uarronis" "uarroni" "uarronem"]))
(def- markers (set-of ["a" "an" "another" "second" "our" "english" "british" "brittish" "new"
                       "alter" "alterum" "noster" "nostrum" "nostri" "anglus" "anglicus" "anglum"
                       "britannus" "nouus" "nouum"]))
(def- friends ["scipio" "laeli" "leli" "lli"])

(defn- tag-content [s tag]
  (def u (string/ascii-upper s))
  (when-let [i (string/find (string "<" tag) u)
             j (string/find ">" s i)
             k (string/find (string "</" tag ">") u j)]
    (string/slice s (+ j 1) k)))

(defn- author [raw]
  (eebo/plain (or (tag-content (or (tag-content raw "SOURCEDESC") "") "AUTHOR") "")))

(defn- friend? [t] (some |(string/has-prefix? $ t) friends))

(defn- terence-at
  "Indices of the Terence words that are not next to Varro."
  [toks]
  (seq [i :range [0 (length toks)]
        :when (terence (toks i))
        :unless (or (varro (get toks (- i 1) "")) (varro (get toks (+ i 1) "")))]
    i))

(defn- window [toks i k]
  (seq [j :range [(max 0 (- i k)) (min (length toks) (+ i k 1))] :unless (= i j)] (toks j)))

(defn- comparisons [toks at]
  (seq [i :in at
        :when (or (some markers (window toks i near)) (= "of" (get toks (+ i 1) "")))]
    [i i]))

(defn- stories
  "Spans [i j] from a Terence word to a friend's name within story-span words,
  or the reverse, not overlapping."
  [toks]
  (def out @[])
  (var i 0)
  (def ok (set-of (terence-at toks)))
  (while (< i (length toks))
    (def t (toks i))
    (def other (cond (ok i) |(friend? (toks $)) (friend? t) |(ok $)))
    (def j (when other (find other (range (+ i 1) (min (length toks) (+ i story-span 1))))))
    (if j
      (do (array/push out [i j]) (set i (+ j 1)))
      (++ i)))
  out)

(defn- row [id text year who title words [i j]]
  (string/join
    (map |(string/replace-all "\t" " " $)
         [id text (string year) who (eebo/short-title title)
          (string/join (array/slice words i (+ j 1)) " ")
          (string/join (array/slice words (max 0 (- i reach)) i) " ")
          (string/join (array/slice words (+ j 1) (min (length words) (+ j 1 reach))) " ")])
    "\t"))

(defn main [_ &opt dir-in]
  (def header "id\ttext\tyear\tauthor\ttitle\tmatch\tbefore\tafter\n")
  (def outs {:s1 (buffer header) :s2 (buffer header) :s3 (buffer header)})
  (def ns @{:s1 0 :s2 0 :s3 0})
  (var searched 0)
  (def files (eebo/xml-files (or dir-in corpus)))
  (when (empty? files) (error "no XML files: run nu research/fetch-eebo-tcp1.nu first"))
  (eachp [n path] files
    (def raw (slurp path))
    (def {:title title :year year} (eebo/header raw))
    (when (and year (<= first-year year last-year))
      (++ searched)
      (def body-start (or (first (peg/find-all ~(* "<TEXT" (set "> ")) raw)) 0))
      (def words (filter |(not (empty? $))
                         (mapcat |(string/split "-" $) (string/split " " (eebo/plain (string/slice raw body-start))))))
      (def toks (map promus/normalise words))
      (def at (terence-at toks))
      (unless (empty? at)
        (def who (author raw))
        (def id (first (string/split "." (last (string/split "/" path)))))
        (each [k ms] [[:s1 (comparisons toks at)] [:s2 (stories toks)] [:s3 (map |[$ $] at)]]
          (each m ms
            (buffer/push (outs k) (row (string k "-" (++ (ns k))) id year who title words m) "\n")))))
    (when (= 0 (mod (+ n 1) 5000))
      (eprint (+ n 1) "/" (length files) " files, " searched " searched")))
  (each k [:s1 :s2 :s3] (spit (string dir "/" k ".tsv") (outs k)))
  (print (length files) " files; " searched " searched; " (ns :s1) " S1, " (ns :s2) " S2, " (ns :s3) " S3 matches"))
