# For each professional playwright in the elegies roster, find his surname
# (any listed spelling, capitalised) after one of his forenames or within ten
# words of a writing word, in EEBO-TCP Phase I texts dated from 1586 to his
# death or 1616, whichever is earlier, leaving out texts catalogued under his
# own name. See STUDY.txt.
#
# Writes:
#   candidates.tsv  every candidate, with forty words of context either side
#   years.tsv       the number of texts in Phase I in each year, 1586-1616
#
#   janet research/paper-trail/extract.janet [corpus-dir]   (from the project root)
#
# Words are normalised as in the Promus study (see research/promus/extract.janet),
# and so are the spellings and forenames below.

(import ../ever-living/extract :as eebo)
(import ../ever-living/summarise :as tsv)
(import ../promus/extract :as promus)

(def corpus "corpora/eebo-tcp1")
(def dir "research/paper-trail")
(def first-year 1586)
(def last-year 1616)
(def near 10)
(def reach 40)

(def forenames
  {"Shakespeare" ["william" "will" "wil" "w"]
   "Marlowe" ["christopher" "kit" "ch" "c"]
   "Kyd" ["thomas" "tho" "tom" "t"]
   "Greene" ["robert" "robin" "rob" "r"]
   "Peele" ["george" "geo" "g"]
   "Nashe" ["thomas" "tho" "tom" "t"]
   "Tarlton" ["thomas" "tho" "tom" "t"]
   "Porter" ["henri" "harri" "h"]
   "Lyly" ["iohn" "i"]
   "Daniel" ["samuel" "sam" "s"]
   "Lodge" ["thomas" "tho" "tom" "t"]
   "Jonson" ["ben" "beniamin" "b"]
   "Drayton" ["michael" "mich" "m"]
   "Dekker" ["thomas" "tho" "tom" "t"]
   "Munday" ["anthoni" "antoni" "anthonie" "a"]
   "Chapman" ["george" "geo" "g"]
   "Heywood" ["thomas" "tho" "tom" "t"]})

(def- writing-prefixes ["poet" "poes" "poem" "writ" "author" "authour" "uers" "rime" "rhime" "comed" "comoed"
                        "traged" "book" "work" "muse" "translat" "sonnet" "epigram" "satir" "pamphlet" "stage"])
(def- writing-words {"wrote" true "plai" true "plais" true "plaies" true "pen" true "pens" true "penn" true})

(defn- writing? [w]
  (or (writing-words w) (some |(string/has-prefix? $ w) writing-prefixes)))

(defn- set-of [ws] (tabseq [w :in ws] w true))

(defn- tag-content [s tag]
  (def u (string/ascii-upper s))
  (when-let [i (string/find (string "<" tag) u)
             j (string/find ">" s i)
             k (string/find (string "</" tag ">") u j)]
    (string/slice s (+ j 1) k)))

(defn- author [raw]
  (eebo/plain (or (tag-content (or (tag-content raw "SOURCEDESC") "") "AUTHOR") "")))

(defn- capital? [w]
  (let [c (first (string/triml w "(\"'[‘“¶•*"))] (and c (<= (chr "A") c (chr "Z")))))

(defn main [_ &opt corpus-dir]
  (def roster
    (seq [r :in (tsv/read-tsv "research/elegies/roster.tsv")
          :when (= "yes" (r :professional))
          :let [slug (last (string/split " " (r :writer)))
                spellings (map promus/normalise (string/split "|" (r :spellings)))]]
      {:writer (r :writer) :slug slug
       :end (min last-year (scan-number (r :died)))
       :spellings (set-of spellings)
       # A possessive or plural ending is allowed, as in the elegies study.
       :forms (set-of (seq [s :in spellings f :in [s (string s "s") (string s "es")]] f))
       :forenames (set-of (map promus/normalise (forenames slug)))}))
  (assert (= 17 (length roster)) "expected seventeen professional playwrights")
  (def files (eebo/xml-files (or corpus-dir corpus)))
  (when (empty? files) (error "no XML files: run nu research/fetch-eebo-tcp1.nu first"))
  (def out @"id\twriter\ttext\tyear\tauthor\ttitle\tmatch\tbefore\tafter\n")
  (def years @{})
  (def counts @{})
  (var total 0)
  (eachp [n path] files
    (def raw (slurp path))
    (def {:title title :year year} (eebo/header raw))
    (when (and year (<= first-year year last-year))
      (put years year (+ 1 (get years year 0)))
      (def id (first (string/split "." (last (string/split "/" path)))))
      (def who (author raw))
      (def who-words (map promus/normalise (string/split " " who)))
      (def body-start (or (first (peg/find-all ~(* "<TEXT" (set "> ")) raw)) 0))
      (def words (filter |(not (empty? $))
                         (mapcat |(string/split "-" $) (string/split " " (eebo/plain (string/slice raw body-start))))))
      (def toks (map promus/normalise words))
      # ws[i] = number of writing words among toks[0..i-1].
      (def ws (array/new (+ 1 (length toks))))
      (array/push ws 0)
      (each t toks (array/push ws (+ (last ws) (if (writing? t) 1 0))))
      (defn writing-near? [i]
        (> (- (ws (min (length toks) (+ i near 1))) (ws (max 0 (- i near))) (if (writing? (toks i)) 1 0)) 0))
      (each r roster
        (when (and (<= year (r :end)) (not (some (r :spellings) who-words)))
          (eachp [i t] toks
            (when (and ((r :forms) t)
                       (capital? (words i))
                       (or ((r :forenames) (get toks (- i 1) ""))
                           (writing-near? i)))
              (def k (+ 1 (get counts [id (r :slug)] 0)))
              (put counts [id (r :slug)] k)
              (++ total)
              (buffer/push out
                (string/join
                  (map |(string/replace-all "\t" " " $)
                       [(string id "-" (r :slug) "-" k) (r :writer) id (string year) who (eebo/short-title title) (words i)
                        (string/join (array/slice words (max 0 (- i reach)) i) " ")
                        (string/join (array/slice words (+ i 1) (min (length words) (+ i 1 reach))) " ")])
                  "\t")
                "\n"))))))
    (when (= 0 (mod (+ n 1) 5000))
      (eprint (+ n 1) "/" (length files) " files")))
  (spit (string dir "/candidates.tsv") out)
  (spit (string dir "/years.tsv")
        (string "year\ttexts\n"
                (string/join (seq [y :range-to [first-year last-year]] (string y "\t" (get years y 0))) "\n")
                "\n"))
  (print (length files) " files; " (sum (values years)) " dated " first-year "-" last-year "; " total " candidates"))
