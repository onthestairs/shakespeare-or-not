# Write the data for the study page's figures. Added after the result was
# reported; the figures draw on the registered measures, except the
# precision by weight, a breakdown made after the reading.
#
# Writes, in figures/:
#   plays.dots.csv          every play's L2 rate, by dramatist, with each
#                           dramatist's median, highest median first
#   precision.bars.csv      the share of sampled matches read as legal, by
#                           the weight of the term
#   shuffles.histogram.csv  Shakespeare's median L2 in each of the 10,000
#                           shuffles of score.janet, in bins of 1, and the
#                           observed median; it first checks that the share
#                           at least as high as observed is score.txt's
#
#   janet research/legal-vocabulary/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/legal-vocabulary")
(def seed 1623)
(def shuffles 10000)
(def sh "Shakespeare")
(def inns ["Marston" "Ford" "May"])
(def uncertain ["Webster" "Middleton"])
(def bands [[0 1] [1 2] [2 3] [3 4] [4 10]])

(defn- median [xs]
  (def s (sorted xs))
  (def n (length s))
  (if (odd? n) (s (div n 2)) (/ (+ (s (- (div n 2) 1)) (s (div n 2))) 2)))

(defn- shuffle! [arr rng]
  (loop [i :down-to [(- (length arr) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (arr i))
    (put arr i (arr j))
    (put arr j t))
  arr)

(defn- median-of [labels rates who]
  (median (seq [[i a] :pairs labels :when (= a who)] (rates i))))

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

(defn main [& _]
  (def style (tabseq [r :in (ev/read-tsv "research/stylometry/key.tsv")] (r :code) (r :author)))
  (def author (tabseq [r :in (ev/read-tsv (string dir "/key.tsv"))] (r :code) (style (r :stylometry))))
  (def counts (ev/read-tsv (string dir "/counts.tsv")))
  (def labels (map |(author ($ :code)) counts))
  (def l2 (map |(scan-number ($ :L2)) counts))
  (os/mkdir (string dir "/figures"))

  # The dots.
  (def authors (sort-by |(- (median-of labels l2 $)) (distinct labels)))
  (defn shown [a] (cond (index-of a inns) (string a " (Inns)") (index-of a uncertain) (string a " (Inns?)") a))
  (def dots @[])
  (each a authors
    (each [i b] (pairs labels)
      (when (= a b) (array/push dots [(shown a) (string/format "%.2f" (l2 i)) (if (= a sh) "filled" "open")])))
    (array/push dots [(shown a) (string/format "%.2f" (median-of labels l2 a)) "median"]))
  (spit-csv "plays.dots.csv" "Dramatist,Weighted terms of law per ten thousand words (L2),Kind" dots)

  # Precision by weight.
  (def weight (tabseq [r :in (ev/read-tsv (string dir "/weights.tsv")) :unless (= "N" (r :term))]
                (r :term) (scan-number (r :weight))))
  (def sample (ev/read-tsv (string dir "/sample.tsv")))
  (spit-csv "precision.bars.csv" "label,percent legal"
            (seq [[lo hi] :in bands
                  :let [xs (filter |(and (>= (weight ($ :term)) lo) (< (weight ($ :term)) hi)) sample)
                        k (count |(= "yes" ($ :legal)) xs)]]
              [(string/format "Weight %s (%d of %d)" (if (= hi 10) (string lo " or more") (string lo "–" hi)) k (length xs))
               (string/format "%.1f" (* 100 (/ k (length xs))))]))

  # The shuffles, drawn exactly as score.janet draws them.
  (def observed (median-of labels l2 sh))
  (def rng (math/rng seed))
  (def shuffled (array ;labels))
  (def bins @{})
  (var hi 0)
  (for _ 0 shuffles
    (shuffle! shuffled rng)
    (def m (median-of shuffled l2 sh))
    (when (>= m observed) (++ hi))
    (def b (math/floor m))
    (put bins b (+ 1 (get bins b 0))))
  (def share (string/format "%.1f%%" (* 100 (/ hi shuffles))))
  (unless (string/find (string "Shakespeare's median in " share) (slurp (string dir "/results/score.txt")))
    (errorf "shuffles disagree with score.txt: %s" share))
  (spit-csv "shuffles.histogram.csv" "Shakespeare's median L2 when the author labels are shuffled,Shuffles,"
            [;(seq [b :in (sorted (keys bins))] [b (bins b) ""])
             [(string/format "%.1f" observed) "" (string/format "His plays: %.1f" observed)]])
  (print "shuffles agree with score.txt (" share "); wrote " dir "/figures"))
