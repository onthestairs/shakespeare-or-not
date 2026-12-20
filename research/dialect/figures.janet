# Write the data for the study page's figures. Added after the result was
# reported; the figures show the registered measures and test, except the
# precision by word and the words most matched, breakdowns made after the
# scores.
#
# Writes, in figures/:
#   funnel.bars.csv      from the glossary's entries to the matches read as
#                        dialect words
#   plays.dots.csv       every play's W1, by dramatist, with each
#                        dramatist's median, highest median first
#   test.histogram.csv   the statistic of the exact test for each of the
#                        42,504 ways of choosing the Midlands group, in bins
#                        of 0.25, and the observed statistic; it first checks
#                        that the share at least as large is score.txt's
#   precision.bars.csv   the share of sampled matches read as the dialect
#                        word, for each word sampled five times or more
#   words.bars.csv       the words matched most often in all the plays
#   shakespeare.bars.csv the words matched most often in Shakespeare's
#
#   janet research/dialect/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/dialect")
(def sh "Shakespeare")
(def bin 0.25)
(def eps 1e-9)
(def min-sampled 5)
(def top-words 15)

(defn- median [xs]
  (def s (sorted xs))
  (def n (length s))
  (if (odd? n) (s (div n 2)) (/ (+ (s (- (div n 2) 1)) (s (div n 2))) 2)))

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

(defn- subsets [n k]
  (def out @[])
  (defn walk [start chosen]
    (if (= k (length chosen))
      (array/push out chosen)
      (loop [i :range [start n]] (walk (+ i 1) [;chosen i]))))
  (walk 0 [])
  out)

(defn main [& _]
  (def style (tabseq [r :in (ev/read-tsv "research/stylometry/key.tsv")] (r :code) (r :author)))
  (def lv (tabseq [r :in (ev/read-tsv "research/legal-vocabulary/key.tsv")] (r :code) (r :stylometry)))
  (def author (tabseq [r :in (ev/read-tsv (string dir "/key.tsv"))] (r :code) (style (lv (r :legal-vocabulary)))))
  (def group (tabseq [r :in (ev/read-tsv (string dir "/birthplaces.tsv"))] (r :author) (r :group)))
  (def counts (ev/read-tsv (string dir "/counts.tsv")))
  (def by-word (ev/read-tsv (string dir "/words-by-play.tsv")))
  (def sample (ev/read-tsv (string dir "/sample.tsv")))
  (os/mkdir (string dir "/figures"))

  # The funnel.
  (def entries (ev/read-tsv (string dir "/entries.tsv")))
  (def heads (ev/read-tsv (string dir "/headwords.tsv")))
  (def words (ev/read-tsv (string dir "/words.tsv")))
  (def kept (filter |(= "1" ($ :kept)) words))
  (def matches (sum (map |(scan-number ($ :matches)) counts)))
  (spit-csv "funnel.bars.csv" "label,count"
            [["Entries found by the splitter" (length entries)]
             ["Real entries once the OCR was read" (count |(not (empty? ($ :headword))) heads)]
             ["Distinct single words not quoting Shakespeare" (length words)]
             ["Words rare in other books (the list)" (length kept)]
             ["Words of the list found in the plays" (length (distinct (map |($ :word) by-word)))]
             ["Matches in the 203 plays" matches]
             ["Matches sampled and read" (length sample)]
             ["Sampled matches that are the dialect word" (count |(= "yes" ($ :dialect)) sample)]])

  # The dots.
  (def w1 @{})
  (each r counts
    (def a (author (r :code)))
    (unless (w1 a) (put w1 a @[]))
    (array/push (w1 a) (scan-number (r :W1))))
  (def meds (tabseq [[a xs] :pairs w1] a (median xs)))
  (def authors (sort-by |(- (meds $)) (keys meds)))
  (defn shown [a] (if (= "midlands" (group a)) (string a " (Midlands)") a))
  (spit-csv "plays.dots.csv" "Dramatist,Warwickshire words per 1000 rare words (W1),Kind"
            (array/concat
              @[] ;(seq [a :in authors]
                     [;(seq [x :in (w1 a)] [(shown a) (string/format "%.2f" x) (if (= a sh) "filled" "open")])
                      [(shown a) (string/format "%.2f" (meds a)) "median"]])))

  # The exact test, as score.janet computes it.
  (def mids (filter |(= "midlands" (group $)) authors))
  (def others (filter |(= "other" (group $)) authors))
  (def vals (map meds [;mids ;others]))
  (defn stat [chosen]
    (def in (tabseq [i :in chosen] i true))
    (- (median (map vals chosen))
       (median (seq [i :range [0 (length vals)] :unless (in i)] (vals i)))))
  (def observed (stat (range (length mids))))
  (def stats (map stat (subsets (length vals) (length mids))))
  (def p (/ (count |(>= $ (- observed eps)) stats) (length stats)))
  (def reported (scan-number (last (peg/match ~(* (thru "W1: Midlands") (thru "p = ") (<- (some (set "0123456789."))))
                                               (slurp (string dir "/results/score.txt"))))))
  (unless (< (math/abs (- p reported)) 0.00005) (errorf "p = %.4f, but score.txt has %.4f" p reported))
  (def bins @{})
  (each s stats (def b (* bin (math/floor (+ eps (/ s bin))))) (put bins b (+ 1 (get bins b 0))))
  (spit-csv "test.histogram.csv" "Midlands median minus the other group's median (W1),Ways of choosing the group,"
            [;(seq [b :in (sorted (keys bins))] [(string/format "%.2f" b) (bins b) ""])
             [(string/format "%.2f" observed) "" (string/format "Observed %.2f" observed)]])

  # Precision by word.
  (def sampled @{})
  (each r sample (put sampled (r :word) (+ 1 (get sampled (r :word) 0))))
  (def often (sort-by |(- (sampled $)) (filter |(>= (sampled $) min-sampled) (keys sampled))))
  (spit-csv "precision.bars.csv" "label,percent dialect"
            (seq [w :in often :let [k (count |(and (= w ($ :word)) (= "yes" ($ :dialect))) sample)]]
              [(string/format "%s (%d of %d)" w k (sampled w)) (string/format "%.1f" (* 100 (/ k (sampled w))))]))

  # The words matched most.
  (defn tally [rows]
    (def t @{})
    (each r rows (put t (r :word) (+ (get t (r :word) 0) (scan-number (r :matches)))))
    (array/slice (sort-by |(- ($ 1)) (pairs t)) 0 (min top-words (length t))))
  (spit-csv "words.bars.csv" "label,matches" (tally by-word))
  (spit-csv "shakespeare.bars.csv" "label,matches" (tally (filter |(= sh (author ($ :code))) by-word)))
  (printf "figures written; exact test p = %.4f" p))
