# Read the key and the counts; compute D and H for each dramatist, fit birth
# year to each over the dramatists with known birth years (Shakespeare
# apart), predict Shakespeare's and Marlowe's, and judge P1-P3. The only
# script that reads key.tsv, and through it the keys of the legal-vocabulary
# and stylometry studies.
#
# A predicted birth year is compared with the thresholds after rounding to
# the nearest whole year.
#
# Writes:
#   results/score.txt    the measures, the fits, the predictions and the
#                        outcome under the registered table
#   results/authors.tsv  each dramatist's counts, D, H and birth year
#   chart.csv            each dramatist's D, in order of birth
#
#   janet research/birth-year/score.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/birth-year")
(def sh "Shakespeare")
(def min-negatives 20)

# The 97.5% point of Student's t, by degrees of freedom.
(def t975 {15 2.131 16 2.120 17 2.110 18 2.101 19 2.093 20 2.086 21 2.080 22 2.074
           23 2.069 24 2.064 25 2.060 26 2.056 27 2.052 28 2.048})

(defn- mean [xs] (/ (sum xs) (length xs)))

(defn- median [xs]
  (def s (sorted xs))
  (def n (length s))
  (if (odd? n) (s (div n 2)) (/ (+ (s (- (div n 2) 1)) (s (div n 2))) 2)))

(defn- fit
  "Least squares of ys on xs: {:a :b :r :s :n :mx :sxx}."
  [xs ys]
  (def n (length xs))
  (def mx (mean xs))
  (def my (mean ys))
  (def sxx (sum (map |(* (- $ mx) (- $ mx)) xs)))
  (def syy (sum (map |(* (- $ my) (- $ my)) ys)))
  (def sxy (sum (map (fn [x y] (* (- x mx) (- y my))) xs ys)))
  (def b (/ sxy sxx))
  (def a (- my (* b mx)))
  (def rss (sum (map (fn [x y] (let [e (- y (+ a (* b x)))] (* e e))) xs ys)))
  {:a a :b b :r (/ sxy (math/sqrt (* sxx syy))) :s (math/sqrt (/ rss (- n 2))) :n n :mx mx :sxx sxx})

(defn- predict [f x]
  (def y (+ (f :a) (* (f :b) x)))
  (def t (or (t975 (- (f :n) 2)) (errorf "no t value for %d degrees of freedom" (- (f :n) 2))))
  (def half (* t (f :s) (math/sqrt (+ 1 (/ 1 (f :n)) (/ (* (- x (f :mx)) (- x (f :mx))) (f :sxx))))))
  [y (- y half) (+ y half)])

(defn- loo-error [xs ys]
  (median (seq [i :range [0 (length xs)]]
            (def keep (filter |(not= $ i) (range (length xs))))
            (def f (fit (map xs keep) (map ys keep)))
            (math/abs (- (ys i) (first (predict f (xs i))))))))

(defn main [& _]
  (def style (tabseq [r :in (ev/read-tsv "research/stylometry/key.tsv")] (r :code) (r :author)))
  (def lv (tabseq [r :in (ev/read-tsv "research/legal-vocabulary/key.tsv")] (r :code) (r :stylometry)))
  (def author (tabseq [r :in (ev/read-tsv (string dir "/key.tsv"))] (r :code) (style (lv (r :legal-vocabulary)))))
  (def born (tabseq [r :in (ev/read-tsv (string dir "/births.tsv")) :unless (empty? (r :born))] (r :author) (scan-number (r :born))))
  (def tot @{})
  (each r (ev/read-tsv (string dir "/counts.tsv"))
    (def a (author (r :code)))
    (unless (tot a) (put tot a @{:plays 0 :do 0 :old 0 :has 0 :hath 0}))
    (def t (tot a))
    (put t :plays (+ 1 (t :plays)))
    (each k [:do :old :has :hath] (put t k (+ (t k) (scan-number (r k))))))
  (defn D [a] (let [t (tot a)] (/ (t :do) (+ (t :do) (t :old)))))
  (defn H [a] (let [t (tot a)] (/ (t :has) (+ (t :has) (t :hath)))))
  (defn enough? [a] (let [t (tot a)] (>= (+ (t :do) (t :old)) min-negatives)))
  (def authors (sort-by |[(get born $ 9999) $] (keys tot)))
  (def few (filter |(not (enough? $)) authors))
  (def fitted (filter |(and (born $) (not= $ sh) (enough? $)) authors))
  (def years (map born fitted))

  (def out @[])
  (defn line [& xs] (array/push out (string ;xs)))
  (line (string/format "%d plays by %d dramatists. Fitted: %d dramatists with known birth years, Shakespeare apart%s."
                       (sum (map |($ :plays) (values tot))) (length tot) (length fitted)
                       (if (empty? few) "" (string "; left out for fewer than " min-negatives " negatives: " (string/join few ", ")))))
  (var outcome nil)
  (each [name measure primary] [["D" D true] ["H" H false]]
    (def f (fit (map measure fitted) years))
    (def err (loo-error (map measure fitted) years))
    (def [p lo hi] (predict f (measure sh)))
    (def [pm _ _] (predict f (measure "Marlowe")))
    (line "")
    (line (string/format "%s: correlation with birth year %.2f; leave-one-out median error %.1f years; fitted line: born = %.1f + %.1f x %s."
                         name (f :r) err (f :a) (f :b) name))
    (line (string/format "Shakespeare: %s = %.1f%%; predicted birth year %d (95%% prediction interval %d–%d), against 1564."
                         name (* 100 (measure sh)) (math/round p) (math/round lo) (math/round hi)))
    (line (string/format "Marlowe: %s = %.1f%%; predicted birth year %d, against 1564." name (* 100 (measure "Marlowe")) (math/round pm)))
    (when primary
      (def p1 (and (>= (f :r) 0.5) (<= err 8)))
      (def year (math/round p))
      (line "")
      (line "P1 " (if p1 "holds" "fails") ". P2 " (if (< year 1564) "holds" "fails") ". P3 " (if (>= year 1559) "holds" "fails") ".")
      (set outcome
        (cond
          (not p1) "P1 fails: D does not date these dramatists' births reliably. #67 stays negligible."
          (>= year 1559) "P1 holds, and Shakespeare's predicted birth year is 1559 or later. #67 stays negligible."
          (>= year 1555) "P1 holds, and Shakespeare's predicted birth year is 1555 to 1558. #67 stays negligible."
          "P1 holds, and Shakespeare's predicted birth year is 1554 or earlier. #67 is raised to weak."))
      (when (> (- hi lo) 20) (line "The prediction interval is wider than twenty years."))
      (line outcome)))

  (os/mkdir (string dir "/results"))
  (spit (string dir "/results/score.txt") (string (string/join out "\n") "\n"))
  (spit (string dir "/results/authors.tsv")
        (string "author\tborn\tplays\tdo\told\tD\thas\thath\tH\n"
                (string/join (seq [a :in authors :let [t (tot a)]]
                               (string/format "%s\t%s\t%d\t%d\t%d\t%.3f\t%d\t%d\t%.3f" a (string (get born a "")) (t :plays)
                                              (t :do) (t :old) (D a) (t :has) (t :hath) (H a))) "\n") "\n"))
  (spit (string dir "/chart.csv")
        (string "label,percent with do\n"
                (string/join (seq [a :in authors]
                               (string/format "%s (%s),%.1f" a (if (born a) (string "b. " (born a)) "b. ?") (* 100 (D a)))) "\n") "\n"))
  (print (string/join out "\n")))
