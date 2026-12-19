# Select the terms weighted 2.0 or more, give the plays new codes (seed
# 1601), find every match of the selected terms, and write the reading
# sheet, in a random order, without codes. Reads the legal-vocabulary
# study's terms, weights, codes and coded texts, but not its key.
#
# Matching is that of research/legal-vocabulary/terms.janet: all the terms
# are matched, longest form first, as in that study, and the matches of the
# terms not selected are then dropped. So a phrase is never split to give a
# selected term inside it.
#
# Writes:
#   codes.tsv    the new codes, with each play's number of words (the
#                sentence marks are not counted)
#   key.tsv      new code and legal-vocabulary code: read only by score.janet
#   matches.tsv  every match: its number, the play's code, the term and its
#                weight. Not used in reading.
#   sheet.tsv    the reading sheet: number, term, the twenty words before
#                the match, the match and the twenty words after it, and
#                empty columns legal and note
#
#   janet research/legal-uses/prepare.janet   (from the project root)

(import ../ever-living/summarise :as ev)
(import ../legal-vocabulary/terms :as t)

(def dir "research/legal-uses")
(def from "research/legal-vocabulary")
(def seed 1601)
(def cut-off 2.0)
(def context 20)

(defn- shuffle! [arr rng]
  # Fisher-Yates.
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
      (unless (empty? w) (array/push out (string/ascii-lower w)))))
  out)

(defn main [& _]
  (def [_ index] (t/load-terms))
  (def weight (tabseq [r :in (ev/read-tsv (string from "/weights.tsv")) :unless (= "N" (r :term))]
                (r :term) (scan-number (r :weight))))
  (def selected (tabseq [[k w] :pairs weight :when (>= w cut-off)] k true))
  (def rng (math/rng seed))
  (def old (shuffle! (map |($ :code) (ev/read-tsv (string from "/codes.tsv"))) rng))
  (def pairs (seq [[i c] :pairs old] [(string/format "U%03d" (+ i 1)) c]))
  (def plays @[])
  (def all @[])
  (each [new c] (sort-by first (array ;pairs))
    (def ws (words-of c))
    (array/push plays [new (count |(not= "|" $) ws)])
    (each [i term] (t/matches index ws)
      (when (selected term)
        (array/push all {:code new :term term :weight (weight term)
                         :before (string/join (array/slice ws (max 0 (- i context)) i) " ")
                         :after (string/join (array/slice ws i (min (length ws) (+ i 1 context))) " ")}))))
  (shuffle! all rng)
  (spit (string dir "/codes.tsv")
        (string "code\twords\n" (string/join (map |(string ($ 0) "\t" ($ 1)) plays) "\n") "\n"))
  (spit (string dir "/key.tsv")
        (string "code\tlegal-vocabulary\n" (string/join (map |(string/join $ "\t") pairs) "\n") "\n"))
  (spit (string dir "/matches.tsv")
        (string "id\tcode\tterm\tweight\n"
                (string/join (seq [[i m] :pairs all]
                               (string/format "M%04d\t%s\t%s\t%.6f" (+ i 1) (m :code) (m :term) (m :weight))) "\n") "\n"))
  (spit (string dir "/sheet.tsv")
        (string "id\tterm\tbefore\tfrom\tlegal\tnote\n"
                (string/join (seq [[i m] :pairs all]
                               (string/format "M%04d\t%s\t%s\t%s\t\t" (+ i 1) (m :term) (m :before) (m :after))) "\n") "\n"))
  (printf "%d terms selected; %d plays; %d matches to read" (length selected) (length plays) (length all)))
