# Read the key, the counts and the read precision sample; compute each
# dramatist's median rates, the exact test, Shakespeare's place, and judge
# P1 and P2 under the registered table. The only script that reads key.tsv,
# and through it the keys of the legal-vocabulary and stylometry studies.
#
# The exact test. The statistic is the median of the Midlands group's
# medians minus the median of the other group's. Every way of choosing five
# of the 24 dramatists of both groups as the Midlands group is computed, and
# p is the share in which the statistic is at least as large as observed.
#
# Writes:
#   results/score.txt    the measures, the test, the predictions and the
#                        outcome under the registered table
#   results/authors.tsv  each dramatist's group, plays and median W1, W2 and
#                        W3, highest W1 first
#   chart.csv            each dramatist's median W1, with the groups marked
#
#   janet research/dialect/score.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/dialect")
(def sh "Shakespeare")
(def alpha 0.05)
(def eps 1e-9)

(defn- median [xs]
  (def s (sorted xs))
  (def n (length s))
  (if (odd? n) (s (div n 2)) (/ (+ (s (- (div n 2) 1)) (s (div n 2))) 2)))

(defn- medians
  "Each author's median of the rate k over his plays."
  [rows k]
  (def by @{})
  (each r rows
    (unless (by (r :author)) (put by (r :author) @[]))
    (array/push (by (r :author)) (scan-number (r k))))
  (tabseq [[a xs] :pairs by] a (median xs)))

(defn- subsets
  "Every k-subset of the indices 0..n-1, as arrays."
  [n k]
  (def out @[])
  (defn walk [start chosen]
    (if (= k (length chosen))
      (array/push out (array ;chosen))
      (loop [i :range [start n]]
        (walk (+ i 1) [;chosen i]))))
  (walk 0 [])
  out)

(defn- exact-test
  "[statistic p] for the Midlands group against the other, on medians meds."
  [meds mids others]
  (def pool [;mids ;others])
  (def vals (map meds pool))
  (defn stat [chosen]
    (def in (tabseq [i :in chosen] i true))
    (- (median (map vals chosen))
       (median (seq [i :range [0 (length pool)] :unless (in i)] (vals i)))))
  (def observed (stat (range (length mids))))
  (def all-subsets (subsets (length pool) (length mids)))
  (def hits (count |(>= (stat $) (- observed eps)) all-subsets))
  [observed (/ hits (length all-subsets)) (length all-subsets)])

(defn- rank
  "Shakespeare's rank, 1 the highest; ties are broken against him."
  [meds]
  (+ 1 (count |(and (not= $ sh) (>= (meds $) (meds sh))) (keys meds))))

(defn main [& _]
  (def style (tabseq [r :in (ev/read-tsv "research/stylometry/key.tsv")] (r :code) (r :author)))
  (def lv (tabseq [r :in (ev/read-tsv "research/legal-vocabulary/key.tsv")] (r :code) (r :stylometry)))
  (def author (tabseq [r :in (ev/read-tsv (string dir "/key.tsv"))] (r :code) (style (lv (r :legal-vocabulary)))))
  (def group (tabseq [r :in (ev/read-tsv (string dir "/birthplaces.tsv"))] (r :author) (r :group)))
  (def counts (map |(put $ :author (author ($ :code))) (ev/read-tsv (string dir "/counts.tsv"))))
  (def m1 (medians counts :W1))
  (def m2 (medians counts :W2))
  (def m3 (medians counts :W3))
  (def authors (sort-by |(- (m1 $)) (keys m1)))
  (each a authors (unless (group a) (errorf "%s is not in birthplaces.tsv" a)))
  (def mids (filter |(= "midlands" (group $)) authors))
  (def others (filter |(= "other" (group $)) authors))
  (def plays (tabseq [a :in authors] a (count |(= a ($ :author)) counts)))

  (defn place [meds]
    (def mid-med (median (map meds mids)))
    (def oth-med (median (map meds others)))
    (def [stat p n] (exact-test meds mids others))
    {:mid mid-med :oth oth-med :stat stat :p p :n n :sh (meds sh) :rank (rank meds)})
  (def w1 (place m1))
  (def w2 (place m2))
  (def w3 (place m3))

  (def p1 (and (> (w1 :stat) 0) (<= (w1 :p) alpha)))
  (def p2 (> (w1 :sh) (w1 :oth)))
  (def outcome
    (cond
      (not p1) "P1 fails: the words do not separate the dramatists from the Midlands. #63 stays weak."
      (>= (w1 :sh) (w1 :mid)) "P1 holds, and Shakespeare's W1 is at or above the Midlands median. #63 is lowered to negligible."
      (> (w1 :sh) (w1 :oth)) "P1 holds, and Shakespeare's W1 is between the two group medians. #63 stays weak."
      "P1 holds, and Shakespeare's W1 is at or below the other group's median. #63 is raised to moderate."))

  # Precision.
  (def sample (ev/read-tsv (string dir "/sample.tsv")))
  (def unread (count |(not (index-of ($ :dialect) ["yes" "no"])) sample))
  (when (> unread 0) (errorf "%d sample rows are not marked yes or no" unread))
  (def k (count |(= "yes" ($ :dialect)) sample))
  (def [lo hi] (ev/wilson k (length sample)))

  (os/mkdir (string dir "/results"))
  (spit (string dir "/results/authors.tsv")
        (string "author\tgroup\tplays\tW1\tW2\tW3\n"
                (string/join (seq [a :in authors]
                               (string/format "%s\t%s\t%d\t%.3f\t%.3f\t%.3f" a (group a) (plays a) (m1 a) (m2 a) (m3 a)))
                             "\n") "\n"))
  (spit (string dir "/chart.csv")
        (string "label,median W1\n"
                (string/join (seq [a :in authors]
                               (string/format "%s%s,%.3f" a (if (= "midlands" (group a)) " (Midlands)" "") (m1 a)))
                             "\n") "\n"))
  (def out @[])
  (defn line [& xs] (array/push out (string ;xs)))
  (line (string/format "%d plays by %d dramatists; Midlands group %s; other group of %d."
                       (length counts) (length authors) (string/join mids ", ") (length others)))
  (each [name w] [["W1" w1] ["W2" w2] ["W3" w3]]
    (line "")
    (line (string/format "%s: Midlands median %.3f, other median %.3f; difference %.3f, exact p = %.4f (%d subsets)."
                         name (w :mid) (w :oth) (w :stat) (w :p) (w :n)))
    (line (string/format "%s: Shakespeare's median %.3f, rank %d of %d." name (w :sh) (w :rank) (length authors))))
  (line "")
  (line (string/format "Precision: %d of %d sampled matches are the dialect word in Northall's sense, %s (95%% CI %s to %s)."
                       k (length sample) (ev/pct (/ k (length sample))) (ev/pct lo) (ev/pct hi)))
  (line "")
  (line "P1 " (if p1 "holds" "fails") ". P2 " (if p2 "holds" "fails") ".")
  (line outcome)
  (spit (string dir "/results/score.txt") (string (string/join out "\n") "\n"))
  (print (string/join out "\n")))
