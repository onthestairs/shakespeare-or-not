# Read the key, the counts and the read precision sample; compute the
# registered measures and judge the predictions P1-P3. The only script that
# reads key.tsv, and through it the stylometry study's key.
#
# Writes:
#   results/score.txt  the measures, the predictions and the outcome under
#                      the registered table
#   results/authors.tsv  each dramatist's plays and median L1 and L2 rates,
#                      highest L2 first
#   chart.csv          each dramatist's median L2, with the Inns of Court
#                      groups marked, for the chart
#
#   janet research/legal-vocabulary/score.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/legal-vocabulary")
(def seed 1623)
(def shuffles 10000)
(def sh "Shakespeare")
(def inns ["Marston" "Ford" "May"])
(def uncertain ["Webster" "Middleton"])
(def rivals ["Jonson" "Middleton" "Webster"])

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

(defn- medians
  "Each author's median rate, from parallel arrays of labels and rates."
  [labels rates]
  (def by @{})
  (eachp [i a] labels
    (unless (by a) (put by a @[]))
    (array/push (by a) (rates i)))
  (tabseq [[a xs] :pairs by] a (median xs)))

(defn- rank
  "Shakespeare's rank among the authors, 1 the highest; ties go his way."
  [meds]
  (+ 1 (count |(> $ (meds sh)) (values meds))))

(defn main [& _]
  (def style (tabseq [r :in (ev/read-tsv "research/stylometry/key.tsv")] (r :code) (r :author)))
  (def author (tabseq [r :in (ev/read-tsv (string dir "/key.tsv"))] (r :code) (style (r :stylometry))))
  (def counts (ev/read-tsv (string dir "/counts.tsv")))
  (def labels (map |(author ($ :code)) counts))
  (def l1 (map |(scan-number ($ :L1)) counts))
  (def l2 (map |(scan-number ($ :L2)) counts))
  (def m1 (medians labels l1))
  (def m2 (medians labels l2))
  (def authors (sort-by |(- (m2 $)) (keys m2)))
  (def comparison (filter |(not (index-of $ [sh ;inns ;uncertain])) authors))
  (defn group-median [meds names] (median (map meds names)))
  (def inns-med (group-median m2 inns))
  (def comp-med (group-median m2 comparison))
  (def r2 (rank m2))
  (def r1 (rank m1))
  (def above (filter |(> (m2 $) (m2 sh)) rivals))

  (def p1 (> inns-med comp-med))
  (def p2 (>= r2 11))
  (def p3 (>= (length above) 2))
  (def above-inns (all |(> (m2 sh) (m2 $)) inns))
  (def outcome
    (cond
      (not p1) "P1 fails: the measure does not separate the dramatists trained in law. #18 stays weak."
      (and (<= r2 3) above-inns) "P1 holds, and Shakespeare ranks 1st to 3rd and above all three Inns of Court dramatists. #18 is raised to moderate."
      (<= r2 10) "P1 holds, and Shakespeare ranks 1st to 10th. #18 stays weak, and its refutation gives his rank."
      "P1 holds, and Shakespeare ranks 11th or lower. #18 is lowered to negligible."))

  # The shuffles: author labels permuted among the plays.
  (def rng (math/rng seed))
  (def shuffled (array ;labels))
  (var inns-hi 0) (var sh-hi 0)
  (for _ 0 shuffles
    (shuffle! shuffled rng)
    (def ms (medians shuffled l2))
    (when (>= (group-median ms inns) inns-med) (++ inns-hi))
    (when (>= (ms sh) (m2 sh)) (++ sh-hi)))

  # Precision.
  (def sample (ev/read-tsv (string dir "/sample.tsv")))
  (def unread (count |(not (index-of ($ :legal) ["yes" "no"])) sample))
  (when (> unread 0) (errorf "%d sample rows are not marked yes or no" unread))
  (def k (count |(= "yes" ($ :legal)) sample))
  (def [lo hi] (ev/wilson k (length sample)))

  (def plays (tabseq [a :in authors] a (count |(= a $) labels)))
  (os/mkdir (string dir "/results"))
  (spit (string dir "/results/authors.tsv")
        (string "author\tplays\tL1\tL2\n"
                (string/join (seq [a :in authors] (string/format "%s\t%d\t%.2f\t%.2f" a (plays a) (m1 a) (m2 a))) "\n") "\n"))
  (spit (string dir "/chart.csv")
        (string "label,median L2\n"
                (string/join (seq [a :in authors]
                               (string/format "%s%s,%.2f" a
                                              (cond (index-of a inns) " (Inns of Court)" (index-of a uncertain) " (Inns uncertain)" "")
                                              (m2 a))) "\n") "\n"))
  (def out @[])
  (defn line [& xs] (array/push out (string ;xs)))
  (line (string/format "%d plays by %d dramatists." (length counts) (length authors)))
  (line (string/format "L2 medians: Inns of Court group %.2f (Marston %.2f, Ford %.2f, May %.2f); comparison group of %d, %.2f."
                       inns-med (m2 "Marston") (m2 "Ford") (m2 "May") (length comparison) comp-med))
  (line (string/format "Shakespeare: median L2 %.2f, rank %d of %d; median L1 %.2f, rank %d." (m2 sh) r2 (length authors) (m1 sh) r1))
  (line (string/format "Above him on L2, of Jonson, Middleton and Webster: %s." (if (empty? above) "none" (string/join above ", "))))
  (line (string/format "Shuffles (%d, seed %d): Inns group median at least as high as observed in %s; Shakespeare's median in %s."
                       shuffles seed (ev/pct (/ inns-hi shuffles)) (ev/pct (/ sh-hi shuffles))))
  (line (string/format "Precision: %d of %d sampled matches are legal uses, %s (95%% CI %s to %s)."
                       k (length sample) (ev/pct (/ k (length sample))) (ev/pct lo) (ev/pct hi)))
  (line "")
  (line "P1 " (if p1 "holds" "fails") ". P2 " (if p2 "holds" "fails") ". P3 " (if p3 "holds" "fails") ".")
  (line outcome)
  (spit (string dir "/results/score.txt") (string (string/join out "\n") "\n"))
  (print (string/join out "\n")))
