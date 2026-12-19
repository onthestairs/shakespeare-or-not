# Search EEBO-TCP Phase I texts dated 1594 or earlier, not by Shakespeare or
# Bacon, for the registered patterns in patterns.tsv and salutations.tsv.
# Writes matches.tsv and salutation-matches.tsv, with forty words of context
# either side of each match.
#
#   janet research/promus/extract.janet   (from the project root)
#
# Words are split at spaces and hyphens and normalised: lower case, u for v,
# i for j and y, letters only, a final e dropped. A pattern is a sequence of
# words; "a|b" is a choice of words and "*" is any one word.

(import ../ever-living/extract :as eebo)
(import ../ever-living/summarise :as tsv)

(def corpus "corpora/eebo-tcp1")
(def dir "research/promus")
(def last-year 1594)
(def reach 40)

# Shakespeare's works, and two plays attributed to him by some, by title.
(def- excluded-titles ["venus and adonis" "lucrec" "titus andronicus" "contention betwixt"
                       "taming of a shrew" "arden of feuersham" "arden of feversham"])
(def- excluded-authors ["shakespeare" "shakspeare" "bacon, francis"])

(defn normalise [w]
  (def out @"")
  (each c (string/ascii-lower w)
    (cond
      (= c (chr "v")) (buffer/push out "u")
      (or (= c (chr "j")) (= c (chr "y"))) (buffer/push out "i")
      (<= (chr "a") c (chr "z")) (buffer/push-byte out c)))
  (when (and (> (length out) 1) (= (last out) (chr "e"))) (buffer/popn out 1))
  (string out))

(defn- tag-content [s tag]
  (def u (string/ascii-upper s))
  (when-let [i (string/find (string "<" tag) u)
             j (string/find ">" s i)
             k (string/find (string "</" tag ">") u j)]
    (string/slice s (+ j 1) k)))

(defn- author [raw]
  (def src (or (tag-content raw "SOURCEDESC") ""))
  (eebo/plain (or (tag-content src "AUTHOR") "")))

(defn- excluded? [title who]
  (def t (string/join (map normalise (string/split " " (string/ascii-lower title))) " "))
  (def a (string/ascii-lower who))
  (or (some |(string/find (string/join (map normalise (string/split " " $)) " ") t) excluded-titles)
      (some |(string/find $ a) excluded-authors)))

(defn compile-pattern
  "A pattern as an array of word sets; nil in place of a set is any word."
  [p]
  (seq [w :in (filter |(not (empty? $)) (string/split " " p))]
    (if (= w "*") nil (tabseq [a :in (string/split "|" w)] (normalise a) true))))

(defn- matches-at? [pat toks i]
  (and (<= (+ i (length pat)) (length toks))
       (all (fn [k] (let [s (pat k)] (or (nil? s) (s (toks (+ i k)))))) (range (length pat)))))

(defn- load-patterns
  "Map each pattern key to its compiled form, from rows with the given columns."
  [rows key-of cols]
  (def out @{})
  (each r rows
    (each c cols
      (def p (get r c ""))
      (unless (empty? p) (put out (key-of r c) (compile-pattern p)))))
  out)

(defn main [& _]
  (def entries (filter |(= "yes" ($ :eligible)) (tsv/read-tsv (string dir "/patterns.tsv"))))
  (def pats (load-patterns entries |(string ($0 :entry) "-" (if (= $1 :pattern1) 1 2)) [:pattern1 :pattern2]))
  (def sals (load-patterns (tsv/read-tsv (string dir "/salutations.tsv")) (fn [r _] (r :form)) [:pattern]))
  # Index patterns by the words their first set allows.
  (defn index [ps]
    (def ix @{})
    (eachp [k p] ps
      (each w (keys (first p)) (put ix w (array/push (get ix w @[]) k))))
    ix)
  (def ix (index pats))
  (def six (index sals))
  (def head "id\tpattern\ttext\tyear\tauthor\ttitle\tmatch\tbefore\tafter\n")
  (def out @"")
  (def sout @"")
  (buffer/push out head)
  (buffer/push sout head)
  (def counts @{})
  (var searched 0)
  (var skipped 0)
  (def files (eebo/xml-files corpus))
  (when (empty? files) (error "no XML files: run nu research/fetch-eebo-tcp1.nu first"))
  (eachp [n path] files
    (def raw (slurp path))
    (def {:title title :year year} (eebo/header raw))
    (when (and year (<= year last-year))
      (def who (author raw))
      (if (excluded? title who)
        (++ skipped)
        (do
          (++ searched)
          (def body-start (or (first (peg/find-all ~(* "<TEXT" (set "> ")) raw)) 0))
          (def words (filter |(not (empty? $))
                             (mapcat |(string/split "-" $) (string/split " " (eebo/plain (string/slice raw body-start))))))
          (def toks (map normalise words))
          (def id (first (string/split "." (last (string/split "/" path)))))
          (defn scan [ix ps buf]
            (eachp [i t] toks
              (each k (get ix t [])
                (def p (ps k))
                (when (matches-at? p toks i)
                  (def c (+ 1 (get counts k 0)))
                  (put counts k c)
                  (buffer/push buf
                    (string/join
                      (map |(string/replace-all "\t" " " $)
                           [(string k "-" c) k id (string year) who (eebo/short-title title)
                            (string/join (array/slice words i (+ i (length p))) " ")
                            (string/join (array/slice words (max 0 (- i reach)) i) " ")
                            (string/join (array/slice words (+ i (length p)) (min (length words) (+ i (length p) reach))) " ")])
                      "\t")
                    "\n")))))
          (scan ix pats out)
          (scan six sals sout))))
    (when (= 0 (mod (+ n 1) 5000))
      (eprint (+ n 1) "/" (length files) " files, " searched " searched")))
  (spit (string dir "/matches.tsv") out)
  (spit (string dir "/salutation-matches.tsv") sout)
  (print (length files) " files; " searched " dated " last-year " or earlier searched; "
         skipped " excluded as Shakespeare's or Bacon's")
  (defn entry-no [k] (scan-number (first (string/split "-" k))))
  (each k (sort (keys pats) |(< (entry-no $0) (entry-no $1)))
    (print "  " k ": " (get counts k 0)))
  (each k (keys sals) (print "  " k ": " (get counts k 0))))
