# Write the data for the study page's figures. Added after the result was
# reported; the figures show the counts and fits already reported, from
# results/authors.tsv.
#
# Writes, in figures/:
#   predictions.dots.csv  each dramatist fitted, with his birth year and the
#                         year predicted from a line fitted to the others;
#                         Shakespeare's from the line fitted to all of them
#   errors.histogram.csv  the leave-one-out errors, in bins of 5 years, with
#                         the registered limit and the median marked
#   cohorts.lines.csv     D and H over all the plays of the dramatists born
#                         in each decade, Shakespeare apart
#   has.bars.csv          each dramatist's H, in order of birth
#
#   janet research/birth-year/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/birth-year")
(def sh "Shakespeare")

(defn- fit
  "Least squares of ys on xs: the line [a b]."
  [xs ys]
  (def mx (/ (sum xs) (length xs)))
  (def my (/ (sum ys) (length ys)))
  (def b (/ (sum (map (fn [x y] (* (- x mx) (- y my))) xs ys)) (sum (map |(* (- $ mx) (- $ mx)) xs))))
  [(- my (* b mx)) b])

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

(defn main [& _]
  (def rows (ev/read-tsv (string dir "/results/authors.tsv")))
  (each r rows
    (each k [:do :old :has :hath] (put r k (scan-number (r k))))
    (put r :born (scan-number (r :born)))
    (put r :D (/ (r :do) (+ (r :do) (r :old))))
    (put r :H (/ (r :has) (+ (r :has) (r :hath)))))
  # As score.janet: known birth year, Shakespeare apart, 20 negatives or more.
  (def fitted (filter |(and ($ :born) (not= sh ($ :author)) (>= (+ ($ :do) ($ :old)) 20)) rows))
  (def shakespeare (find |(= sh ($ :author)) rows))

  (def dots @[])
  (def errors @[])
  (each r (sort-by |[($ :born) ($ :author)] @[;fitted shakespeare])
    (def others (filter |(not= $ r) fitted))
    (def [a b] (fit (map |($ :D) others) (map |($ :born) others)))
    (def p (+ a (* b (r :D))))
    (unless (= r shakespeare) (array/push errors (math/abs (- p (r :born)))))
    (array/push dots [(r :author) (r :born) "filled"] [(r :author) (math/round p) "open"]))
  (os/mkdir (string dir "/figures"))
  (spit-csv "predictions.dots.csv" "label,Year of birth,kind" dots)

  (def sorted-errors (sorted errors))
  (def n (length sorted-errors))
  (def median (if (odd? n) (sorted-errors (div n 2)) (/ (+ (sorted-errors (- (div n 2) 1)) (sorted-errors (div n 2))) 2)))
  (def bins @{})
  (each e errors (let [x (* 5 (math/floor (/ e 5)))] (put bins x (+ 1 (get bins x 0)))))
  (spit-csv "errors.histogram.csv" "Error of the prediction (years),Dramatists,"
            [;(seq [x :range-to [0 (max ;(keys bins)) 5]] [x (get bins x 0) ""])
             [8 "" "limit"]
             [(/ (math/round (* 10 median)) 10) "" "median"]])

  (def decades (sorted (distinct (seq [r :in rows :when (and (r :born) (not= sh (r :author)))] (* 10 (math/floor (/ (r :born) 10)))))))
  (spit-csv "cohorts.lines.csv" "Decade of birth,series,Percent"
            (catseq [d :in decades
                     :let [in (filter |(and ($ :born) (not= sh ($ :author)) (= d (* 10 (math/floor (/ ($ :born) 10))))) rows)
                           t (fn [k] (sum (map |($ k) in)))]]
              [[(string d "s") "Negatives with do" (string/format "%.1f" (* 100 (/ (t :do) (+ (t :do) (t :old)))))]
               [(string d "s") "has and does" (string/format "%.1f" (* 100 (/ (t :has) (+ (t :has) (t :hath)))))]]))

  (spit-csv "has.bars.csv" "label,percent has and does"
            (seq [r :in rows]
              [(string (r :author) (if (r :born) (string " (b. " (r :born) ")") " (b. ?)")) (string/format "%.1f" (* 100 (r :H)))]))
  (printf "median error %.1f, Shakespeare predicted %d" median (math/round (+ ;(let [[a b] (fit (map |($ :D) fitted) (map |($ :born) fitted))] [a (* b (shakespeare :D))]))))
  (print "wrote " dir "/figures"))
