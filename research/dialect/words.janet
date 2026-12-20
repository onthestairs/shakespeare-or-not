# Make the list of Warwickshire words from headwords.tsv and the flags of
# entries.tsv, write each word's forms, and find how many texts of the
# reference corpus use any of them. Reads no play.
#
# A word enters the list if its entry is flagged neither var nor
# shakespeare, and its headword is a single word or a hyphenated compound.
# The headword is lower-cased, with "v" as "u" and "j" as "i"; a leading or
# trailing apostrophe (Northall's mark of stress, as in "Anend'") is
# dropped. Headwords that come out the same are one word, under the first
# entry.
#
# Forms. The stems are the headword; with a final "e" added, or removed;
# and with a final "y" as "ie". Each stem is a form, and so is each stem
# with "s", "es", "ed", "d", "'d" and "ing", a final "e" being dropped
# before "ed" and "ing". In a hyphenated headword the endings go on the last
# part, and each form is written twice, closed up and as separate words.
# A form already given to an earlier word is not given again.
#
# Rarity. The reference corpus is research/legal-vocabulary/reference.tsv:
# the 5,773 Phase I texts of 1580-1642 that are not plays. A text uses a
# word if the matcher of research/legal-vocabulary/terms.janet finds any of
# its forms in the text's words, normalised as there. df is the number of
# texts that use the word. A word is kept if df is at most 1% of the
# reference texts.
#
# Writes:
#   words.tsv  word, entry (n in entries.tsv), common (the entry's flag),
#              df, kept (1 or 0), forms (separated by "|")
#
#   janet research/dialect/words.janet   (from the project root)

(import ../ever-living/extract :as eebo)
(import ../ever-living/summarise :as ev)
(import ../legal-vocabulary/terms :as t)

(def corpus "corpora/eebo-tcp1")
(def dir "research/dialect")
(def share 0.01)
(def endings ["s" "es" "ed" "d" "'d" "ing"])

(defn- file-id [path]
  (def base (string/slice path (+ 1 (last (string/find-all "/" path)))))
  (string/slice base 0 (string/find "." base)))

(defn spell [h]
  (var w (->> (string/ascii-lower h) (string/replace-all "v" "u") (string/replace-all "j" "i")))
  (while (string/has-prefix? "'" w) (set w (string/slice w 1)))
  (while (string/has-suffix? "'" w) (set w (string/slice w 0 -2)))
  w)

(defn- stems [w]
  (distinct
    (filter |(not (empty? $))
            [w
             (if (string/has-suffix? "e" w) (string/slice w 0 -2) (string w "e"))
             (if (string/has-suffix? "y" w) (string (string/slice w 0 -2) "ie") w)])))

(defn- endings-of [s]
  (def bare (if (string/has-suffix? "e" s) (string/slice s 0 -2) s))
  [s ;(seq [e :in endings]
        (if (and (string/has-suffix? "e" s) (or (= e "ed") (= e "ing")))
          (string bare e)
          (string s e)))])

(defn forms-of
  "The forms of a spelled headword, each as an array of words."
  [w]
  (def parts (filter |(not (empty? $)) (string/split "-" w)))
  (def head (array/slice parts 0 -2))
  (def out @[])
  (each s (stems (last parts))
    (each f (endings-of s)
      (def ws [;head f])
      (array/push out (string/join ws ""))
      (when (> (length ws) 1) (array/push out (string/join ws " ")))))
  (distinct out))

(defn main [& _]
  (def flags (tabseq [r :in (ev/read-tsv (string dir "/entries.tsv"))] (r :n) r))
  (def words @[])
  (def seen-word @{})
  (def seen-form @{})
  (each r (ev/read-tsv (string dir "/headwords.tsv"))
    (def e (flags (r :n)))
    (def h (r :headword))
    (when (and (not (empty? h))
               (= "0" (e :var)) (= "0" (e :shakespeare))
               (not (string/find " " h)))
      (def w (spell h))
      (unless (or (empty? w) (seen-word w))
        (put seen-word w true)
        (def fs (filter |(not (seen-form $)) (forms-of w)))
        (each f fs (put seen-form f true))
        (array/push words @{:word w :entry (r :n) :common (e :common) :forms fs}))))
  (def index @{})
  (each wd words
    (each f (wd :forms)
      (def ws (string/split " " f))
      (unless (index (ws 0)) (put index (ws 0) @[]))
      (array/push (index (ws 0)) [(wd :word) ws])))
  (eachp [_ fs] index (sort-by |(- (length ($ 1))) fs))
  (def ref (tabseq [r :in (ev/read-tsv "research/legal-vocabulary/reference.tsv")] (r :id) true))
  (def df @{})
  (var n 0)
  (each path (eebo/xml-files corpus)
    (when (ref (file-id path))
      (++ n)
      (def raw (slurp path))
      (def body (string/slice raw (or (string/find "</HEADER>" raw) 0)))
      (each w (distinct (map |($ 1) (t/matches index (t/normalise body))))
        (put df w (+ 1 (get df w 0))))
      (when (zero? (% n 500)) (print n " reference texts read") (flush))))
  (unless (= n (length ref)) (errorf "found %d of the %d reference texts" n (length ref)))
  (def limit (* share n))
  (spit (string dir "/words.tsv")
        (string "word\tentry\tcommon\tdf\tkept\tforms\n"
                (string/join (seq [wd :in words :let [d (get df (wd :word) 0)]]
                               (string/join [(wd :word) (wd :entry) (wd :common) (string d)
                                             (if (<= d limit) "1" "0") (string/join (wd :forms) "|")] "\t"))
                             "\n")
                "\n"))
  (printf "%d words from %d reference texts; %d kept (df <= %.2f)"
          (length words) n (count |(<= (get df ($ :word) 0) limit) words) limit))
