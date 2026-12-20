# Read the independent reader's codes and compute the registered measures:
# T, N and R for each playwright, as in the paper-trail study, with the
# registered window and with the career window; Shakespeare's rank under each;
# and the agreement with the paper-trail codes on the texts coded in both.
# Reports the result under the registered rule.
#
# Writes:
#   results/summary.txt  the measures and the result
#   chart.csv            R for each playwright, registered window, highest first
#
#   janet research/paper-trail-2/summarise.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/paper-trail-2")
(def first-year 1586)
(def last-year 1616)

(def first-print
  {"William Shakespeare" 1593 "Christopher Marlowe" 1590 "Thomas Kyd" 1588 "Robert Greene" 1586
   "George Peele" 1586 "Thomas Nashe" 1589 "Richard Tarlton" 1586 "Henry Porter" 1599
   "John Lyly" 1586 "Samuel Daniel" 1586 "Thomas Lodge" 1586 "Ben Jonson" 1600
   "Michael Drayton" 1591 "Thomas Dekker" 1600 "Anthony Munday" 1586 "George Chapman" 1594
   "Thomas Heywood" 1599})

(defn- rank-of [rows key]
  (def s (find |(= "William Shakespeare" ($ :writer)) rows))
  (+ 1 (count |(> ($ key) (s key)) rows)))

(defn main [& _]
  (def roster (seq [r :in (ev/read-tsv "research/elegies/roster.tsv") :when (= "yes" (r :professional))]
                {:writer (r :writer) :end (min last-year (scan-number (r :died)))}))
  (def years (tabseq [r :in (ev/read-tsv (string dir "/years.tsv"))] (scan-number (r :year)) (scan-number (r :texts))))
  (def candidates (ev/read-tsv (string dir "/candidates.tsv")))
  (def codes (ev/read-tsv (string dir "/codes.tsv")))
  (defn texts-in [from to] (sum (seq [y :range-to [from to]] (get years y 0))))
  (defn year-of [t] (scan-number ((find |(= t ($ :text)) candidates) :year)))
  (def rows
    (seq [{:writer w :end end} :in roster]
      (def found (distinct (seq [c :in candidates :when (= w (c :writer))] (c :text))))
      (def read (filter |(= w ($ :writer)) codes))
      (def yes (filter |(= "yes" ($ :code)) read))
      (def share (if (empty? read) 0 (/ (length yes) (length read))))
      (def t (* (length found) share))
      (def n (texts-in first-year end))
      # Career window: the texts with candidates dated from the first print
      # year, times the same share of yes among those read in that window.
      (def start (first-print w))
      (def found2 (filter |(>= (year-of $) start) found))
      (def read2 (filter |(>= (year-of ($ :text)) start) read))
      (def yes2 (count |(= "yes" ($ :code)) read2))
      (def t2 (if (empty? read2) 0 (* (length found2) (/ yes2 (length read2)))))
      (def n2 (texts-in start end))
      {:writer w :end end :start start :found (length found) :read (length read) :yes (length yes)
       :t t :n n :r (/ (* 1000 t) n) :t2 t2 :n2 n2 :r2 (if (> n2 0) (/ (* 1000 t2) n2) 0)}))
  (def rank (rank-of rows :r))
  (def rank2 (rank-of rows :r2))
  (def result
    (cond (<= 9 rank 16) "rank 9 to 16: the earlier result is robust to the corrections."
          (<= rank 8) "rank 1 to 8: the earlier result is fragile; #7's rating rests on a search that undercounted Shakespeare relative to his fellows."
          "rank 17: the earlier result is fragile in the other direction."))
  # Agreement with the paper-trail codes, on pairs coded in both.
  (def first-codes (tabseq [r :in (ev/read-tsv "research/paper-trail/codes.tsv")] [(r :writer) (r :text)] (r :code)))
  (def both (seq [r :in codes :let [c (first-codes [(r :writer) (r :text)])] :when c] [r c]))
  (def agree (count (fn [[r c]] (= c (r :code))) both))
  (def out @[])
  (defn line [& xs] (array/push out (string ;xs)))
  (line "Registered window (1586 to death or 1616):")
  (line "playwright\twindow\ttexts with candidates\tread\tyes\tT\tN\tR")
  (each r (sort-by |(- ($ :r)) rows)
    (line (string/format "%s\t1586-%d\t%d\t%d\t%d\t%.1f\t%d\t%.2f"
                         (r :writer) (r :end) (r :found) (r :read) (r :yes) (r :t) (r :n) (r :r))))
  (line "")
  (line (string/format "Shakespeare: rank %d of %d." rank (length rows)))
  (line "Result: " result)
  (line "")
  (line "Career window (first print, or 1586, to death or 1616), secondary:")
  (line "playwright\twindow\tT\tN\tR")
  (each r (sort-by |(- ($ :r2)) rows)
    (line (string/format "%s\t%d-%d\t%.1f\t%d\t%.2f" (r :writer) (r :start) (r :end) (r :t2) (r :n2) (r :r2))))
  (line (string/format "Shakespeare, career window: rank %d of %d." rank2 (length rows)))
  (line "")
  (line (string/format "Agreement with the paper-trail codes: %d of %d pairs coded in both." agree (length both)))
  (each [r c] both
    (unless (= c (r :code))
      (line (string/format "  %s\t%s\tpaper-trail %s, independent %s\t%s" (r :writer) (r :text) c (r :code) (r :note)))))
  (os/mkdir (string dir "/results"))
  (spit (string dir "/results/summary.txt") (string (string/join out "\n") "\n"))
  (spit (string dir "/chart.csv")
        (string "label,texts naming him as a writer per 1000 texts\n"
                (string/join (seq [r :in (sort-by |(- ($ :r)) rows)] (string/format "%s,%.2f" (r :writer) (r :r))) "\n")
                "\n"))
  (print (string/join out "\n")))
