# Count the terms of law in every coded play, and draw the precision sample.
# Reads only the coded texts, codes.tsv, terms.tsv and weights.tsv.
#
# A play's words are those of its prepared text, lower-cased, read as one
# stream, so that a phrase may run across a verse line but not across the end
# of a sentence ("|"). Matching is that of terms.janet. The number of words
# excludes the sentence marks.
#
# Writes:
#   counts.tsv   for each play: words, matches, weighted matches, and the rates
#                L1 (matches per 10,000 words) and L2 (weighted matches per
#                10,000 words)
#   terms-by-play.tsv  for each play and term matched, the number of matches
#   sample.tsv   200 matches drawn without replacement, each with probability
#                proportional to its weight (seed 1623), in a random order,
#                with the twenty words before the match, the match's first
#                word and the twenty after it, and an empty column, legal,
#                for the reading
#
#   janet research/legal-vocabulary/count.janet   (from the project root)

(import ../ever-living/summarise :as ev)
(import ./terms :as t)

(def dir "research/legal-vocabulary")
(def seed 1623)
(def sample-size 200)
(def context 20)

(defn- words-of [code]
  (def out @[])
  (each line (string/split "\n" (slurp (string dir "/build/texts/" code ".txt")))
    (each w (string/split " " line)
      (unless (empty? w) (array/push out (string/ascii-lower w)))))
  out)

(defn main [& _]
  (def [_ index] (t/load-terms))
  (def weight (tabseq [r :in (ev/read-tsv (string dir "/weights.tsv")) :unless (= "N" (r :term))]
                (r :term) (scan-number (r :weight))))
  (def codes (map |($ :code) (ev/read-tsv (string dir "/codes.tsv"))))
  (def rows @[])
  (def by-term @[])
  (def all @[])
  (each c codes
    (def ws (words-of c))
    (def n (count |(not= "|" $) ws))
    (def ms (t/matches index ws))
    (def w (sum (map |(weight ($ 1)) ms)))
    (array/push rows [c n (length ms) (string/format "%.4f" w)
                      (string/format "%.3f" (/ (* 10000 (length ms)) n))
                      (string/format "%.3f" (/ (* 10000 w) n))])
    (def per @{})
    (each [_ term] ms (put per term (+ 1 (get per term 0))))
    (each term (sorted (keys per)) (array/push by-term [c term (per term)]))
    (each [i term] ms
      (array/push all {:code c :term term :weight (weight term)
                       :before (string/join (array/slice ws (max 0 (- i context)) i) " ")
                       :after (string/join (array/slice ws i (min (length ws) (+ i 1 context))) " ")})))
  (spit (string dir "/counts.tsv")
        (string "code\twords\tmatches\tweighted\tL1\tL2\n"
                (string/join (map |(string/join (map string $) "\t") rows) "\n") "\n"))
  (spit (string dir "/terms-by-play.tsv")
        (string "code\tterm\tmatches\n"
                (string/join (map |(string/join (map string $) "\t") by-term) "\n") "\n"))

  # Weighted sampling without replacement (Efraimidis and Spirakis): each
  # match gets the key u^(1/w), for u uniform on (0, 1), and the 200 largest
  # keys are taken. The sample is then shuffled, so that it is read in no
  # order of play or term.
  (def rng (math/rng seed))
  (def keyed (seq [m :in all :when (> (m :weight) 0)]
               [(math/pow (math/rng-uniform rng) (/ 1 (m :weight))) m]))
  (sort-by |(- ($ 0)) keyed)
  (def sample (map |($ 1) (array/slice keyed 0 (min sample-size (length keyed)))))
  (loop [i :down-to [(- (length sample) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def x (sample i)) (put sample i (sample j)) (put sample j x))
  (spit (string dir "/sample.tsv")
        (string "id\tcode\tterm\tbefore\tfrom\tlegal\n"
                (string/join (seq [[i m] :pairs sample]
                               (string/format "S%03d\t%s\t%s\t%s\t%s\t" (+ i 1) (m :code) (m :term) (m :before) (m :after)))
                             "\n") "\n"))
  (printf "%d plays, %d matches; %d in the precision sample" (length codes) (length all) (length sample)))
