# For each writer in roster.tsv, find his surname (any listed spelling,
# capitalised) within forty words of a word about death or memory, in
# EEBO-TCP Phase I texts dated from his year of death to seven years after.
# Writes candidates.tsv with forty words of context either side.
#
#   janet research/elegies/extract.janet   (from the project root)
#   janet research/elegies/extract.janet corpora/eebo-tcp1 research/elegies/beaumont.tsv research/elegies/beaumont-candidates.tsv

(import ../ever-living/extract :as eebo)
(import ../ever-living/summarise :as tsv)

(def corpus "corpora/eebo-tcp1")
(def dir "research/elegies")
(def window 7)
(def reach 40)

(defn- normalise
  "Lower case, u for v, i for j and y, without punctuation, hyphens or the
  transcription's line-break mark."
  [w]
  (def out @"")
  (each c (string/ascii-lower w)
    (cond
      (= c (chr "v")) (buffer/push out "u")
      (or (= c (chr "j")) (= c (chr "y"))) (buffer/push out "i")
      (<= (chr "a") c (chr "z")) (buffer/push-byte out c)))
  (string out))

(def- death-prefixes ["elegi" "epitaph" "epiced" "obsequ" "funeral" "hearse" "herse" "tomb" "toomb"
                      "graue" "monument" "death" "dead" "died" "dide" "deceas" "memori" "ghost" "mourn"])

(defn- death-word? [w]
  (or (= w "late") (some |(string/has-prefix? $ w) death-prefixes)))

(defn- slug [writer]
  (def name (first (string/split "," writer)))
  (last (string/split " " name)))

(defn main [_ &opt corpus-dir roster-file out-file]
  (def roster (seq [r :in (tsv/read-tsv (or roster-file (string dir "/roster.tsv")))]
                (def spellings (string/split "|" (r :spellings)))
                (merge r {:died (scan-number (r :died))
                          :slug (slug (r :writer))
                          :forms (tabseq [s :in spellings f :in [s (string s "s") (string s "es")]] f true)})))
  (def first-year (min ;(map |($ :died) roster)))
  (def last-year (+ window (max ;(map |($ :died) roster))))
  (def files (eebo/xml-files (or corpus-dir corpus)))
  (def out @"id\twriter\tyear\ttitle\tmatch\tbefore\tafter\n")
  (def counts @{})
  (var in-range 0)
  (eachp [n path] files
    (def raw (slurp path))
    (def {:title title :year year} (eebo/header raw))
    (when (and year (<= first-year year last-year))
      (++ in-range)
      (def body-start (or (first (peg/find-all ~(* "<TEXT" (set "> ")) raw)) 0))
      (def words (string/split " " (eebo/plain (string/slice raw body-start))))
      (def norm (map normalise words))
      # deaths[i] = number of death words among words[0..i-1].
      (def deaths (array/new (+ 1 (length words))))
      (array/push deaths 0)
      (each w norm (array/push deaths (+ (last deaths) (if (death-word? w) 1 0))))
      (def id (first (string/split "." (last (string/split "/" path)))))
      (each r roster
        (when (<= (r :died) year (+ (r :died) window))
          (eachp [i w] norm
            (when (and ((r :forms) w)
                       (let [c (first (string/triml (words i) "(\"'[‘“¶•*"))] (and c (<= (chr "A") c (chr "Z"))))
                       (> (- (deaths (min (length words) (+ i reach 1))) (deaths (max 0 (- i reach)))) 0))
              (def k (+ 1 (get counts [id (r :slug)] 0)))
              (put counts [id (r :slug)] k)
              (buffer/push out
                (string/join
                  (map |(string/replace-all "\t" " " $)
                       [(string id "-" (r :slug) "-" k) (r :writer) (string year) (eebo/short-title title) (words i)
                        (string/join (array/slice words (max 0 (- i reach)) i) " ")
                        (string/join (array/slice words (+ i 1) (min (length words) (+ i 1 reach))) " ")])
                  "\t")
                "\n"))))))
    (when (= 0 (mod (+ n 1) 2000))
      (eprint (+ n 1) "/" (length files) " files, " in-range " in range")))
  (def out-path (or out-file (string dir "/candidates.tsv")))
  (spit out-path out)
  (print (length files) " files; " in-range " dated " first-year "-" last-year "; "
         (sum (values counts)) " candidates -> " out-path))
