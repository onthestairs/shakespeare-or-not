# Write the data for the study page's figures. Added after the result was
# reported; the figures draw on the registered measure, U, and on the
# readings, and the breakdowns by play and by term were not registered.
#
# Writes, in figures/:
#   plays.dots.csv          every play's U, by dramatist, with each
#                           dramatist's median, highest median first
#   top-plays.bars.csv      the twelve plays with the highest U
#   terms.bars.csv          the twelve terms with the most legal uses
#   reading.bars.csv        for the twelve terms with the most matches, the
#                           share read as legal uses
#   shakespeare.bars.csv    the ten terms Shakespeare's plays use most often
#                           in a legal sense
#   shuffles.histogram.csv  Shakespeare's median U in each of the 10,000
#                           shuffles of score.janet, in bins of 0.1, and the
#                           observed median; it first checks that the share
#                           at least as high as observed is score.txt's
#
#   janet research/legal-uses/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/legal-uses")
(def seed 1623)
(def shuffles 10000)
(def sh "Shakespeare")
(def inns ["Marston" "Ford" "May"])
(def uncertain ["Webster" "Middleton"])

# Short titles for the plays that can appear among the twelve, by EEBO-TCP
# unit. The transcriptions' titles are the first words of the title page.
(def short-titles
  {"A15519" "The Three Ladies of London"
   "A07507" "The Phoenix"
   "A15517" "The Three Lords and Three Ladies of London"
   "A18400" "All Fools"
   "A07511" "A Trick to Catch the Old One"
   "A11954#5" "The Comedy of Errors"
   "A19883" "The Wits"
   "A50090" "The City Madam"
   "A03217" "If You Know Not Me Part 2"
   "A16923" "The Antipodes"
   "A07241" "A New Way to Pay Old Debts"
   "A07505" "Michaelmas Term"})

# Glosses for the terms whose matched form is not the word read.
(def glosses {"bote" "bote: boot" "gard" "gard: guard"})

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

(defn- top [n counts]
  (array/slice (sort-by |[(- ($ 1)) ($ 0)] (pairs counts)) 0 (min n (length counts))))

(defn main [& _]
  (def style (tabseq [r :in (ev/read-tsv "research/stylometry/key.tsv")] (r :code) r))
  (def lv (tabseq [r :in (ev/read-tsv "research/legal-vocabulary/key.tsv")] (r :code) (r :stylometry)))
  (def play (tabseq [r :in (ev/read-tsv (string dir "/key.tsv"))] (r :code) (style (lv (r :legal-vocabulary)))))
  (def sheet (ev/read-tsv (string dir "/sheet.tsv")))
  (def legal (tabseq [r :in sheet] (r :id) (= "yes" (r :legal))))
  (def matches (ev/read-tsv (string dir "/matches.tsv")))
  (def plays (ev/read-tsv (string dir "/codes.tsv")))
  (def uses @{})
  (each m matches
    (when (legal (m :id)) (put uses (m :code) (+ 1 (get uses (m :code) 0)))))
  (def labels (map |((play ($ :code)) :author) plays))
  (def u (map |(/ (* 10000 (get uses ($ :code) 0)) (scan-number ($ :words))) plays))
  (os/mkdir (string dir "/figures"))

  # The dots.
  (def authors (sort-by |(- (median-of labels u $)) (distinct labels)))
  (defn shown [a] (cond (index-of a inns) (string a " (Inns)") (index-of a uncertain) (string a " (Inns?)") a))
  (def dots @[])
  (each a authors
    (each [i b] (pairs labels)
      (when (= a b) (array/push dots [(shown a) (string/format "%.2f" (u i)) (if (= a sh) "filled" "open")])))
    (array/push dots [(shown a) (string/format "%.2f" (median-of labels u a)) "median"]))
  (spit-csv "plays.dots.csv" "Dramatist,Legal uses of technical terms of law per ten thousand words (U),Kind" dots)

  # The plays with the highest U.
  (def ranked (array/slice (sort-by |(- (u $)) (range (length plays))) 0 12))
  (spit-csv "top-plays.bars.csv" "label,U"
            (seq [i :in ranked :let [p (play ((plays i) :code))]]
              (def title (or (short-titles (p :unit)) (errorf "no short title for %s, %s" (p :unit) (p :title))))
              [(string title " (" (p :author) ")") (string/format "%.1f" (u i))]))

  # The terms.
  (def by-term @{})
  (def yes-term @{})
  (def sh-term @{})
  (each m matches
    (def t (m :term))
    (put by-term t (+ 1 (get by-term t 0)))
    (when (legal (m :id))
      (put yes-term t (+ 1 (get yes-term t 0)))
      (when (= sh ((play (m :code)) :author)) (put sh-term t (+ 1 (get sh-term t 0))))))
  (spit-csv "terms.bars.csv" "label,legal uses" (top 12 yes-term))
  (spit-csv "reading.bars.csv" "label,percent legal"
            (seq [[t n] :in (top 12 by-term) :let [k (get yes-term t 0)]]
              [(string/format "%s (%d of %d)" (get glosses t t) k n) (string/format "%.0f" (* 100 (/ k n)))]))
  (spit-csv "shakespeare.bars.csv" "label,legal uses" (top 10 sh-term))

  # The shuffles, drawn exactly as score.janet draws them.
  (def observed (median-of labels u sh))
  (def rng (math/rng seed))
  (def shuffled (array ;labels))
  (def bins @{})
  (var hi 0)
  (for _ 0 shuffles
    (shuffle! shuffled rng)
    (def m (median-of shuffled u sh))
    (when (>= m observed) (++ hi))
    (def b (/ (math/floor (* 10 m)) 10))
    (put bins b (+ 1 (get bins b 0))))
  (def share (string/format "%.1f%%" (* 100 (/ hi shuffles))))
  (unless (string/find (string "Shakespeare's median in " share) (slurp (string dir "/results/score.txt")))
    (errorf "shuffles disagree with score.txt: %s" share))
  (spit-csv "shuffles.histogram.csv" "Shakespeare's median U when the author labels are shuffled,Shuffles,"
            [;(seq [b :in (sorted (keys bins))] [(string/format "%.1f" b) (bins b) ""])
             [(string/format "%.2f" observed) "" (string/format "His plays: %.2f" observed)]])
  (print "shuffles agree with score.txt (" share "); wrote " dir "/figures"))
