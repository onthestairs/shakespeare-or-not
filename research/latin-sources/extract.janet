# Find seven Latin works, and their authors, in EEBO-TCP Phase I texts dated
# 1570-1650, with forty words of context either side, in two searches (see
# STUDY.txt):
#
#   s1.tsv  every work word and author word in the eight books on schooling
#   s2.tsv  in all other texts, a work word within thirty words of a school word
#
#   janet research/latin-sources/extract.janet [corpus-dir]   (from the project root)
#
# Words are normalised as in the Promus study (see research/promus/extract.janet).

(import ../ever-living/extract :as eebo)
(import ../promus/extract :as promus)

(def corpus "corpora/eebo-tcp1")
(def dir "research/latin-sources")
(def first-year 1570)
(def last-year 1650)
(def ovid-span 5)
(def school-span 30)
(def reach 40)

(def schooling ["A21975" "A07883" "A68296" "A16865" "A16864" "A89146" "A37084" "A44384"])

(defn- set-of [ws] (tabseq [w :in ws] w true))
(def- ovid (set-of ["ouid" "ouids" "ouidius" "ouidi" "ouidio" "ouidium" "naso" "nasonis"]))
(def- fasti (set-of ["fasti" "fastis" "fastorum" "fastos"]))
(def- amores (set-of ["amores" "amorum"]))
(def- school-words (set-of ["puer" "pueri" "pueris" "puerorum" "boi" "bois" "boies"]))

(defn- prefix? [t & ps] (some |(string/has-prefix? $ t) ps))

(defn- window [toks i k]
  (seq [j :range [(max 0 (- i k)) (min (length toks) (+ i k 1))] :unless (= i j)] (toks j)))

(defn- work-at
  "The work, L1-L7, that the word at i is a match for, or nil."
  [toks i]
  (def t (toks i))
  (cond
    (prefix? t "menaechm" "menechm") "L1"
    (and (prefix? t "amphitr") (not (prefix? t "amphitrit"))) "L2"
    (prefix? t "mostellar") "L3"
    (fasti t) "L4"
    (prefix? t "metamorphos") "L5"
    (and (amores t) (some ovid (window toks i ovid-span))) "L6"
    (prefix? t "iuuenal") "L7"))

(defn- author-at [t]
  (cond
    (prefix? t "plaut") "plautus"
    (ovid t) "ovid"
    (prefix? t "iuuenal") "juvenal"))

(defn- school? [t]
  (or (school-words t) (prefix? t "schol" "school" "scool" "grammar")))

(defn- s1-matches [toks]
  (seq [i :range [0 (length toks)]
        :let [k (or (work-at toks i) (author-at (toks i)))]
        :when k]
    [k i]))

(defn- s2-matches
  "Work words with a school word near. A match within school-span words of the
  last match kept for the same work overlaps it, and is dropped."
  [toks]
  (def last-kept @{})
  (seq [i :range [0 (length toks)]
        :let [k (work-at toks i)]
        :when (and k (some school? (window toks i school-span)))
        :unless (when-let [j (last-kept k)] (<= (- i j) school-span))]
    (put last-kept k i)
    [k i]))

(defn- row [id text year who title words key i]
  (string/join
    (map |(string/replace-all "\t" " " $)
         [id key text (string year) who (eebo/short-title title) (words i)
          (string/join (array/slice words (max 0 (- i reach)) i) " ")
          (string/join (array/slice words (+ i 1) (min (length words) (+ i 1 reach))) " ")])
    "\t"))

(defn- tag-content [s tag]
  (def u (string/ascii-upper s))
  (when-let [i (string/find (string "<" tag) u)
             j (string/find ">" s i)
             k (string/find (string "</" tag ">") u j)]
    (string/slice s (+ j 1) k)))

(defn- author [raw]
  (eebo/plain (or (tag-content (or (tag-content raw "SOURCEDESC") "") "AUTHOR") "")))

(defn main [_ &opt dir-in]
  (def header "id\twork\ttext\tyear\tauthor\ttitle\tmatch\tbefore\tafter\n")
  (def outs {:s1 (buffer header) :s2 (buffer header)})
  (def ns @{:s1 0 :s2 0})
  (def in-s1 (set-of schooling))
  (var searched 0)
  (def files (eebo/xml-files (or dir-in corpus)))
  (when (empty? files) (error "no XML files: run nu research/fetch-eebo-tcp1.nu first"))
  (eachp [n path] files
    (def raw (slurp path))
    (def {:title title :year year} (eebo/header raw))
    (when (and year (<= first-year year last-year))
      (++ searched)
      (def id (first (string/split "." (last (string/split "/" path)))))
      (def body-start (or (first (peg/find-all ~(* "<TEXT" (set "> ")) raw)) 0))
      (def words (filter |(not (empty? $))
                         (mapcat |(string/split "-" $) (string/split " " (eebo/plain (string/slice raw body-start))))))
      (def toks (map promus/normalise words))
      (def k (if (in-s1 id) :s1 :s2))
      (def ms (if (= k :s1) (s1-matches toks) (s2-matches toks)))
      (unless (empty? ms)
        (def who (author raw))
        (each [key i] ms
          (buffer/push (outs k) (row (string k "-" (++ (ns k))) id year who title words key i) "\n"))))
    (when (= 0 (mod (+ n 1) 5000))
      (eprint (+ n 1) "/" (length files) " files, " searched " searched")))
  (each k [:s1 :s2] (spit (string dir "/" k ".tsv") (outs k)))
  (print (length files) " files; " searched " searched; " (ns :s1) " S1, " (ns :s2) " S2 matches"))
