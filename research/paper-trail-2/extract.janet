# The paper-trail search (research/paper-trail/extract.janet), with the
# corrections registered in STUDY.txt, for every playwright:
#   C1  writing words are also checked with the final e kept
#   C2  two adjacent words, joined, are also checked against the spellings
#   C3  Latin forenames are added
#   C4  a writing word may fall within twenty words, not ten
#
# Writes:
#   candidates.tsv  every candidate, with forty words of context either side
#   years.tsv       the number of texts in Phase I in each year, 1586-1616
#
#   janet research/paper-trail-2/extract.janet [corpus-dir]   (from the project root)
#
# Words are normalised as in the Promus study (see research/promus/extract.janet),
# and so are the spellings and forenames below.

(import ../ever-living/extract :as eebo)
(import ../ever-living/summarise :as tsv)
(import ../promus/extract :as promus)

(def corpus "corpora/eebo-tcp1")
(def dir "research/paper-trail-2")
(def first-year 1586)
(def last-year 1616)
(def near 20)
(def reach 40)

(def forenames
  (let [thomas ["thomas" "tho" "tom" "t" "thomam" "thomae" "thoma"]
        george ["george" "geo" "g" "georgius" "georgii" "georgio" "georgium"]]
    {"Shakespeare" ["william" "will" "wil" "w" "gulielmus" "gulielmi" "gulielmo" "gulielmum"
                    "guilielmus" "guilielmi" "guilielmo" "guilielmum" "gul" "guil"]
     "Marlowe" ["christopher" "kit" "ch" "c" "christophorus" "christophori" "christophoro" "christophorum"]
     "Kyd" thomas
     "Greene" ["robert" "robin" "rob" "r" "robertus" "roberti" "roberto" "robertum"]
     "Peele" george
     "Nashe" thomas
     "Tarlton" thomas
     "Porter" ["henri" "harri" "h" "henricus" "henrici" "henrico" "henricum"]
     "Lyly" ["iohn" "i" "iohannes" "iohannis" "iohanni" "iohannem" "ioannes" "ioannis" "ioanni" "ioannem"]
     "Daniel" ["samuel" "sam" "s" "samuelis" "samuelem"]
     "Lodge" thomas
     "Jonson" ["ben" "beniamin" "b" "beniaminus" "beniamini" "beniamino" "beniaminum"]
     "Drayton" ["michael" "mich" "m" "michaelis" "michaelem"]
     "Dekker" thomas
     "Munday" ["anthoni" "antoni" "anthonie" "a" "antonius" "antonii" "antonio" "antonium"
               "anthonius" "anthonii" "anthonio" "anthonium"]
     "Chapman" george
     "Heywood" thomas}))

(def- writing-prefixes ["poet" "poes" "poem" "writ" "author" "authour" "uers" "rime" "rhime" "comed" "comoed"
                        "traged" "book" "work" "muse" "translat" "sonnet" "epigram" "satir" "pamphlet" "stage"])
(def- writing-words {"wrote" true "plai" true "plais" true "plaies" true "pen" true "pens" true "penn" true})

(defn- writing? [w]
  (or (writing-words w) (some |(string/has-prefix? $ w) writing-prefixes)))

(defn- keep-e
  "Normalised as in the Promus study, but with the final e kept (C1)."
  [w]
  (def out @"")
  (each c (string/ascii-lower w)
    (cond
      (= c (chr "v")) (buffer/push out "u")
      (or (= c (chr "j")) (= c (chr "y"))) (buffer/push out "i")
      (<= (chr "a") c (chr "z")) (buffer/push-byte out c)))
  (string out))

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
      (defn wr? [i] (or (writing? (toks i)) (writing? (keep-e (words i)))))
      (each i (range (length toks)) (array/push ws (+ (last ws) (if (wr? i) 1 0))))
      (defn writing-near? [i]
        (> (- (ws (min (length toks) (+ i near 1))) (ws (max 0 (- i near))) (if (wr? i) 1 0)) 0))
      # The surname at i, alone or joined with the next word (C2).
      (defn surname-at? [r i]
        (or ((r :forms) (toks i))
            (and (< (+ i 1) (length toks)) ((r :forms) (promus/normalise (string (words i) (words (+ i 1))))))))
      (each r roster
        (when (and (<= year (r :end)) (not (some (r :spellings) who-words)))
          (eachp [i t] toks
            (when (and (surname-at? r i)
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
