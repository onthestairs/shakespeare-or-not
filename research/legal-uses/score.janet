# Read the key, the readings and the consistency check; compute the
# registered measures and judge the predictions P1-P3. The only script that
# reads key.tsv, and through it the keys of the legal-vocabulary and
# stylometry studies.
#
# Writes:
#   results/score.txt    the measures, the predictions and the outcome under
#                        the registered table
#   results/authors.tsv  each dramatist's plays and median U and W, highest
#                        U first
#   results/plays.tsv    each play's words, legal uses, U and W
#   chart.csv            each dramatist's median U, for the chart
#
#   janet research/legal-uses/score.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/legal-uses")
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
    (def x (arr i))
    (put arr i (arr j))
    (put arr j x))
  arr)

(defn- medians [labels rates]
  (def by @{})
  (eachp [i a] labels
    (unless (by a) (put by a @[]))
    (array/push (by a) (rates i)))
  (tabseq [[a xs] :pairs by] a (median xs)))

(defn- rank [meds] (+ 1 (count |(> $ (meds sh)) (values meds))))

(defn main [& _]
  (def style (tabseq [r :in (ev/read-tsv "research/stylometry/key.tsv")] (r :code) (r :author)))
  (def lv (tabseq [r :in (ev/read-tsv "research/legal-vocabulary/key.tsv")] (r :code) (r :stylometry)))
  (def author (tabseq [r :in (ev/read-tsv (string dir "/key.tsv"))] (r :code) (style (lv (r :legal-vocabulary)))))
  (def sheet (ev/read-tsv (string dir "/sheet.tsv")))
  (def unread (count |(not (index-of ($ :legal) ["yes" "no"])) sheet))
  (when (> unread 0) (errorf "%d matches are not yet read" unread))
  (def legal (tabseq [r :in sheet] (r :id) (= "yes" (r :legal))))
  (def matches (ev/read-tsv (string dir "/matches.tsv")))
  (def plays (ev/read-tsv (string dir "/codes.tsv")))
  (def uses @{}) (def wsum @{})
  (each m matches
    (when (legal (m :id))
      (put uses (m :code) (+ 1 (get uses (m :code) 0)))
      (put wsum (m :code) (+ (scan-number (m :weight)) (get wsum (m :code) 0)))))
  (def labels (map |(author ($ :code)) plays))
  (def words (map |(scan-number ($ :words)) plays))
  (def u (seq [[i p] :pairs plays] (/ (* 10000 (get uses (p :code) 0)) (words i))))
  (def w (seq [[i p] :pairs plays] (/ (* 10000 (get wsum (p :code) 0)) (words i))))
  (def mu (medians labels u))
  (def mw (medians labels w))
  (def authors (sort-by |(- (mu $)) (keys mu)))
  (def comparison (filter |(not (index-of $ [sh ;inns ;uncertain])) authors))
  (defn group-median [meds names] (median (map meds names)))
  (def inns-med (group-median mu inns))
  (def comp-med (group-median mu comparison))
  (def ru (rank mu))
  (def rw (rank mw))
  (def above (filter |(> (mu $) (mu sh)) rivals))
  (def p1 (> inns-med comp-med))
  (def p2 (>= ru 11))
  (def p3 (>= (length above) 2))
  (def above-inns (all |(> (mu sh) (mu $)) inns))
  (def outcome
    (cond
      (not p1) "P1 fails: the measure does not separate the dramatists trained in law. #18 stays weak."
      (and (<= ru 3) above-inns) "P1 holds, and Shakespeare ranks 1st to 3rd and above all three Inns of Court dramatists. #18 is raised to moderate."
      (<= ru 10) "P1 holds, and Shakespeare ranks 1st to 10th. #18 stays weak, and its refutation gives his rank."
      "P1 holds, and Shakespeare ranks 11th or lower. #18 is lowered to negligible."))

  (def rng (math/rng seed))
  (def shuffled (array ;labels))
  (var inns-hi 0) (var sh-hi 0)
  (for _ 0 shuffles
    (shuffle! shuffled rng)
    (def ms (medians shuffled u))
    (when (>= (group-median ms inns) inns-med) (++ inns-hi))
    (when (>= (ms sh) (mu sh)) (++ sh-hi)))

  (def recheck (ev/read-tsv (string dir "/recheck.tsv")))
  (def agree (count (fn [r] (= (r :legal) (if (legal (r :id)) "yes" "no"))) recheck))
  (def total-legal (count |(legal ($ :id)) matches))

  (os/mkdir (string dir "/results"))
  (def per (tabseq [a :in authors] a (count |(= a $) labels)))
  (spit (string dir "/results/authors.tsv")
        (string "author\tplays\tU\tW\n"
                (string/join (seq [a :in authors] (string/format "%s\t%d\t%.2f\t%.2f" a (per a) (mu a) (mw a))) "\n") "\n"))
  (spit (string dir "/results/plays.tsv")
        (string "code\tauthor\twords\tuses\tU\tW\n"
                (string/join (seq [[i p] :pairs plays]
                               (string/format "%s\t%s\t%d\t%d\t%.3f\t%.3f" (p :code) (labels i) (words i)
                                              (get uses (p :code) 0) (u i) (w i))) "\n") "\n"))
  (spit (string dir "/chart.csv")
        (string "label,median U\n"
                (string/join (seq [a :in authors]
                               (string/format "%s%s,%.2f" a
                                              (cond (index-of a inns) " (Inns of Court)" (index-of a uncertain) " (Inns uncertain)" "")
                                              (mu a))) "\n") "\n"))
  (def out @[])
  (defn line [& xs] (array/push out (string ;xs)))
  (line (string/format "%d plays by %d dramatists; %d matches read, %d legal (%.1f%%)."
                       (length plays) (length authors) (length matches) total-legal (* 100 (/ total-legal (length matches)))))
  (line (string/format "Consistency: the second reading agrees with the first on %d of %d." agree (length recheck)))
  (line (string/format "U medians: Inns of Court group %.2f (Marston %.2f, Ford %.2f, May %.2f); comparison group of %d, %.2f."
                       inns-med (mu "Marston") (mu "Ford") (mu "May") (length comparison) comp-med))
  (line (string/format "Shakespeare: median U %.2f, rank %d of %d; median W %.2f, rank %d." (mu sh) ru (length authors) (mw sh) rw))
  (line (string/format "Above him on U, of Jonson, Middleton and Webster: %s." (if (empty? above) "none" (string/join above ", "))))
  (line (string/format "Shuffles (%d, seed %d): Inns group median at least as high as observed in %s; Shakespeare's median in %s."
                       shuffles seed (ev/pct (/ inns-hi shuffles)) (ev/pct (/ sh-hi shuffles))))
  (line "")
  (line "P1 " (if p1 "holds" "fails") ". P2 " (if p2 "holds" "fails") ". P3 " (if p3 "holds" "fails") ".")
  (line outcome)
  (spit (string dir "/results/score.txt") (string (string/join out "\n") "\n"))
  (print (string/join out "\n")))
