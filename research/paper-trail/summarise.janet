# Read the codes and compute the registered measures for each playwright: T,
# the estimated texts in his window naming him as a writer; N, the texts in
# Phase I in his window; and R = 1,000 T / N. Ranks the seventeen by R, and
# judges P1-P2 and the outcome under the registered table.
#
# Writes:
#   results/summary.txt  the measures, the predictions and the outcome
#   chart.csv            R for each playwright, highest first
#
#   janet research/paper-trail/summarise.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/paper-trail")
(def first-year 1586)
(def last-year 1616)

(defn main [& _]
  (def roster (seq [r :in (ev/read-tsv "research/elegies/roster.tsv") :when (= "yes" (r :professional))]
                {:writer (r :writer) :end (min last-year (scan-number (r :died)))}))
  (def years (tabseq [r :in (ev/read-tsv (string dir "/years.tsv"))] (scan-number (r :year)) (scan-number (r :texts))))
  (def candidates (ev/read-tsv (string dir "/candidates.tsv")))
  (def codes (ev/read-tsv (string dir "/codes.tsv")))
  (def rows
    (seq [{:writer w :end end} :in roster]
      (def found (length (distinct (seq [c :in candidates :when (= w (c :writer))] (c :text)))))
      (def read (filter |(= w ($ :writer)) codes))
      (def yes (count |(= "yes" ($ :code)) read))
      (def t (if (empty? read) 0 (* found (/ yes (length read)))))
      (def n (sum (seq [y :range-to [first-year end]] (get years y 0))))
      {:writer w :end end :found found :read (length read) :yes yes :t t :n n :r (/ (* 1000 t) n)}))
  (def ranked (sort-by |(- ($ :r)) rows))
  (def shakespeare (find |(= "William Shakespeare" ($ :writer)) rows))
  # Ties take the better rank.
  (def rank (+ 1 (count |(> ($ :r) (shakespeare :r)) rows)))
  (def p1 (<= rank 8))
  (def p2 (>= (shakespeare :yes) 10))
  (def outcome
    (cond (<= rank 8) "Shakespeare ranks 1 to 8: #7 is lowered to weak."
          (<= rank 16) "Shakespeare ranks 9 to 16: #7 stays moderate."
          "Shakespeare ranks 17: #7 is raised to strong."))
  (def out @[])
  (defn line [& xs] (array/push out (string ;xs)))
  (line "playwright\twindow\ttexts with candidates\tread\tyes\tT\tN\tR")
  (each r ranked
    (line (string/format "%s\t1586-%d\t%d\t%d\t%d\t%.1f\t%d\t%.2f"
                         (r :writer) (r :end) (r :found) (r :read) (r :yes) (r :t) (r :n) (r :r))))
  (line "")
  (line (string/format "Shakespeare: R = %.2f, rank %d of %d." (shakespeare :r) rank (length rows)))
  (line "P1 " (if p1 "holds" "fails") ". P2 " (if p2 "holds" "fails")
        (string/format " (%d texts coded yes)." (shakespeare :yes)))
  (line outcome)
  (os/mkdir (string dir "/results"))
  (spit (string dir "/results/summary.txt") (string (string/join out "\n") "\n"))
  (spit (string dir "/chart.csv")
        (string "label,texts naming him as a writer per 1000 texts\n"
                (string/join (seq [r :in ranked] (string/format "%s,%.2f" (r :writer) (r :r))) "\n")
                "\n"))
  (print (string/join out "\n")))
