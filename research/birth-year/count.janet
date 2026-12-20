# Give the plays new codes (seed 1607) and count, in each, the negatives with
# "do" and the old negatives, and the forms "has"/"does" and "hath"/"doth".
# Reads the legal-vocabulary study's codes and coded texts, but not its key.
#
# Writes:
#   codes.tsv   the new codes, with each play's number of words
#   key.tsv     new code and legal-vocabulary code: read only by score.janet
#   counts.tsv  for each play: do (negatives with "do"), old (old
#               negatives), has (has, does), hath (hath, doth)
#
#   janet research/birth-year/count.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/birth-year")
(def from "research/legal-vocabulary")
(def seed 1607)

# The subjects that take the plain form of the verb.
(def subjects ["i" "we" "you" "ye" "they"])
# The verbs, in their plain form, and in the past; spellings after v -> u.
(def plain ["know" "knowe" "think" "thinke" "care" "doubt" "fear" "feare" "mean" "meane"
            "see" "say" "speak" "speake" "hear" "heare" "loue" "like"])
(def past ["knew" "knewe" "thought" "cared" "car'd" "doubted" "doubt'd" "feared" "fear'd" "feard"
           "meant" "ment" "saw" "sawe" "said" "sayd" "saide" "spake" "spoke" "heard" "loued" "lou'd"
           "liked" "lik'd"])
(def do-forms ["do" "doe" "doo" "did"])
(def dont-forms ["don't" "dont" "do'nt"])
(def has-forms ["has" "ha's" "does" "do's" "doe's"])
(def hath-forms ["hath" "doth"])

(defn- shuffle! [arr rng]
  (loop [i :down-to [(- (length arr) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def x (arr i))
    (put arr i (arr j))
    (put arr j x))
  arr)

(defn- words-of [code]
  (def out @[])
  (each line (string/split "\n" (slurp (string from "/build/texts/" code ".txt")))
    (each w (string/split " " line)
      (unless (empty? w)
        (array/push out (->> (string/ascii-lower w) (string/replace-all "v" "u") (string/replace-all "j" "i"))))))
  out)

(defn- in? [x xs] (truthy? (index-of x xs)))

(defn count-play
  "The counts for one play's words: [do old has hath]."
  [ws]
  (var d 0) (var o 0) (var h 0) (var hh 0)
  (def n (length ws))
  (defn at [i] (if (< i n) (ws i) ""))
  (eachp [i w] ws
    (when (in? w has-forms) (++ h))
    (when (in? w hath-forms) (++ hh))
    (when (in? w subjects)
      (cond
        # I do not know
        (and (in? (at (+ i 1)) do-forms) (= "not" (at (+ i 2))) (in? (at (+ i 3)) plain)) (++ d)
        # I don't know
        (and (in? (at (+ i 1)) dont-forms) (in? (at (+ i 2)) plain)) (++ d)
        # I know not, I knew not
        (and (or (in? (at (+ i 1)) plain) (in? (at (+ i 1)) past)) (= "not" (at (+ i 2)))) (++ o))))
  [d o h hh])

(defn main [& _]
  (def old (shuffle! (map |($ :code) (ev/read-tsv (string from "/codes.tsv"))) (math/rng seed)))
  (def pairs (seq [[i c] :pairs old] [(string/format "B%03d" (+ i 1)) c]))
  (def rows @[])
  (each [new c] (sort-by first (array ;pairs))
    (def ws (words-of c))
    (array/push rows [new (count |(not= "|" $) ws) ;(count-play ws)]))
  (spit (string dir "/codes.tsv")
        (string "code\twords\n" (string/join (map |(string ($ 0) "\t" ($ 1)) rows) "\n") "\n"))
  (spit (string dir "/key.tsv")
        (string "code\tlegal-vocabulary\n" (string/join (map |(string/join $ "\t") pairs) "\n") "\n"))
  (spit (string dir "/counts.tsv")
        (string "code\tdo\told\thas\thath\n"
                (string/join (map |(string/join (map string [($ 0) ;(array/slice $ 2)]) "\t") rows) "\n") "\n"))
  (printf "%d plays counted" (length rows)))
