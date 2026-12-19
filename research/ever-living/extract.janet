# Find every "ever-living" (any spelling) in EEBO-TCP Phase I texts dated
# 1550-1650, with forty words of context either side. Writes matches.tsv.
#
#   janet research/ever-living/extract.janet   (from the project root)

(def corpus "corpora/eebo-tcp1")
(def out-path "research/ever-living/matches.tsv")
(def first-year 1550)
(def last-year 1650)
(def context-words 40)

(defn xml-files [dir]
  (def out @[])
  (defn walk [d]
    (each f (sort (os/dir d))
      (def p (string d "/" f))
      (case (os/stat p :mode)
        :directory (walk p)
        :file (when (string/has-suffix? ".xml" f) (array/push out p)))))
  (walk dir)
  out)

(def- strip-tags (peg/compile ~(* "<" (thru ">"))))
(def- spaces (peg/compile ~(some (set " \t\r\n"))))

(defn plain [s]
  (->> s
       (peg/replace-all strip-tags " ")
       (string/replace-all "&amp;" "&")
       (string/replace-all "&lt;" "<")
       (string/replace-all "&gt;" ">")
       (peg/replace-all spaces " ")
       (string/trim)))

(defn- tag-content
  "Content of the first <TAG>...</TAG> in s, case-insensitively, or nil."
  [s tag]
  (def u (string/ascii-upper s))
  (when-let [i (string/find (string "<" tag) u)
             j (string/find ">" s i)
             k (string/find (string "</" tag ">") u j)]
    (string/slice s (+ j 1) k)))

(defn header
  "Title and year of the original printed book, from the source description."
  [raw]
  (def src (or (tag-content raw "SOURCEDESC") (tag-content raw "TEIHEADER") ""))
  (def year (when-let [d (tag-content src "DATE")
                       m (peg/match ~(* (any (if-not (range "09") 1)) (<- (4 (range "09")))) d)]
              (scan-number (first m))))
  {:title (plain (or (tag-content src "TITLE") "")) :year year})

# "ever" + optional hyphen or space + "living", with u/v and i/y variation.
# The preceding character must not be a letter (excludes "never", "whatever").
(def- ever-living
  (peg/compile ~(* (! (> -1 (range "az"))) "e" (set "uv") "er" (? (set "- ")) "l" (set "iy") (set "uv") "ing")))

# Context windows are cut by bytes, so the outermost word may be a fragment
# of a multi-byte character; it is always dropped.
(defn- words-before [s i n]
  (def from (max 0 (- i (* 12 n))))
  (def ws (string/split " " (string/trim (string/slice s from i))))
  (when (> from 0) (array/remove ws 0))
  (string/join (array/slice ws (max 0 (- (length ws) n))) " "))

(defn- words-after [s i n]
  (def to (min (length s) (+ i (* 12 n))))
  (def ws (string/split " " (string/trim (string/slice s i to))))
  (when (< to (length s)) (array/pop ws))
  (string/join (array/slice ws 0 (min n (length ws))) " "))

(defn- short-title [t]
  (if (<= (length t) 120) t
    (string/slice t 0 (or (last (string/find-all " " (string/slice t 0 120))) 0))))

(defn- tsv-safe [s] (string/replace-all "\t" " " s))

(defn main [_ &opt dir]
  (def files (xml-files (or dir corpus)))
  (when (empty? files) (error "no XML files: run nu research/fetch-eebo-tcp1.nu first"))
  (def out @"id\tyear\ttitle\tmatch\tbefore\tafter\n")
  (var in-range 0)
  (var hits 0)
  (eachp [n path] files
    (def raw (slurp path))
    (def {:title title :year year} (header raw))
    (when (and year (<= first-year year last-year))
      (++ in-range)
      (def body-start (or (first (peg/find-all ~(* "<TEXT" (set "> ")) raw)) 0))
      (def text (plain (string/slice raw body-start)))
      (def lower (string/ascii-lower text))
      (def id (first (string/split "." (last (string/split "/" path)))))
      (eachp [k i] (peg/find-all ever-living lower)
        (++ hits)
        # Measure the match in the lower-cased copy; take its original spelling from text.
        (def len (length (first (peg/match ~(<- (thru "ing")) lower i))))
        (def m (string/slice text i (+ i len)))
        (buffer/push out (string/join (map tsv-safe
                                           [(string id "-" (+ k 1)) (string year) (short-title title)
                                            m (words-before text i context-words)
                                            (words-after text (+ i (length m)) context-words)])
                                      "\t")
                     "\n")))
    (when (= 0 (mod (+ n 1) 2000))
      (eprint (+ n 1) "/" (length files) " files, " in-range " in range, " hits " matches")))
  (spit out-path out)
  (print (length files) " files; " in-range " dated " first-year "-" last-year "; " hits " matches -> " out-path))
