# Write the data for the study page's figures. Added after the result was
# reported; the figures show the measures already reported, writer by
# writer.
#
# Writes, in figures/:
#   lag.dots.csv        for each writer commemorated in print, the years
#                       from death to the first commemoration; playwrights
#                       filled, Shakespeare among them
#   outcomes.bars.csv   how the writers' deaths were marked, for the
#                       professional playwrights and for all writers,
#                       Shakespeare apart
#
#   janet research/elegies/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/elegies")
(def sh "William Shakespeare")

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

# Names for the chart, by roster entry, where the roster's is long.
(def short-names {"Thomas Sackville, Lord Buckhurst, Earl of Dorset" "Buckhurst"
                  "Queen Elizabeth I" "Queen Elizabeth"})

(defn- surname [w] (or (short-names w) (last (string/split " " w))))

(defn main [& _]
  (def roster (ev/read-tsv (string dir "/roster.tsv")))
  (def died (tabseq [r :in roster] (r :writer) (scan-number (r :died))))
  (def decisions (tabseq [r :in (ev/read-tsv (string dir "/decisions.tsv"))] (r :id) (r :decision)))
  # writer -> earliest year of a commemoration, and of any notice
  (def first-c @{})
  (def first-n @{})
  (each c (ev/read-tsv (string dir "/candidates.tsv"))
    (def d (decisions (c :id)))
    (def y (scan-number (c :year)))
    (def w (c :writer))
    (when (= d "commemoration") (put first-c w (min y (get first-c w y))))
    (when (index-of d ["commemoration" "notice"]) (put first-n w (min y (get first-n w y)))))
  (os/mkdir (string dir "/figures"))

  # The lags.
  (def commemorated (sort-by |[(- (first-c $) (died $)) (died $)] (keys first-c)))
  (spit-csv "lag.dots.csv" "Writer,Years from death to the first commemoration in print,Kind"
            (seq [w :in commemorated :let [r (find |(= w ($ :writer)) roster)]]
              [(string/format "%s (d. %d)" (surname w) (died w))
               (- (first-c w) (died w))
               (if (= "yes" (r :professional)) "filled" "open")]))

  # The outcomes.
  (defn outcome [w]
    (def lag (when-let [y (first-c w)] (- y (died w))))
    (cond
      (and lag (<= lag 2)) 0
      (and lag (<= lag 7)) 1
      (first-n w) 2
      3))
  (def names ["within two years" "in two to seven years" "a notice only" "nothing found"])
  (defn rows-for [label ws]
    (def counts (array/new-filled 4 0))
    (each w ws (update counts (outcome w) inc))
    (seq [[i n] :pairs names] [(string/format "%s: %s" label n) (counts i)]))
  (def others (filter |(not= sh ($ :writer)) roster))
  (spit-csv "outcomes.bars.csv" "label,writers"
            [;(rows-for "Playwrights" (map |($ :writer) (filter |(= "yes" ($ :professional)) others)))
             ;(rows-for "All writers" (map |($ :writer) others))])
  (print "wrote " dir "/figures"))
