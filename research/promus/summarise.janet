# Combine patterns.tsv, matches.tsv and the analyst's decisions.tsv; print the
# share of eligible Promus entries found in print by other writers before
# 1595 (F), overall and by class, with 95% Wilson intervals, then the number
# of texts with "good morrow" or "good night" as a salutation. Writes chart.csv.
#
#   janet research/promus/summarise.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/promus")
(def min-read 50)
(def classes [["quotation" "Quotations"] ["saying" "Sayings"] ["form" "Forms of speech"]])
(def decisions ["same" "different" "excluded" "not reviewed"])

(defn- share [label k n]
  (def [lo hi] (ev/wilson k n))
  (print (string/format "  %-18s %2d/%d = %s (95%% CI %s–%s)" label k n (ev/pct (/ k n)) (ev/pct lo) (ev/pct hi))))

(defn- date-order [ms]
  (sort-by |[(scan-number ($ :year)) ($ :text) (scan-number (last (string/split "-" ($ :id))))] ms))

(defn main [& _]
  (def entries (filter |(= "yes" ($ :eligible)) (ev/read-tsv (string dir "/patterns.tsv"))))
  (def dec (tabseq [d :in (ev/read-tsv (string dir "/decisions.tsv"))] (d :id) d))
  (def by-entry @{})
  (each m (ev/read-tsv (string dir "/matches.tsv"))
    (def d (or (dec (m :id)) (errorf "%s: no decision" (m :id))))
    (unless (index-of (d :decision) decisions) (errorf "%s: bad decision %s" (m :id) (d :decision)))
    (def e (first (string/split "-" (m :pattern))))
    (put by-entry e (array/push (get by-entry e @[]) (merge m d))))

  # An entry is found if any match is judged the same. Matches must be read in
  # date order up to the first judged the same, or at least min-read of them.
  (defn found? [e]
    (def ms (date-order (get by-entry (e :entry) @[])))
    (def first-same (find-index |(= "same" ($ :decision)) ms))
    (def must-read (if first-same (+ first-same 1) (min min-read (length ms))))
    (each m (array/slice ms 0 must-read)
      (when (= "not reviewed" (m :decision)) (errorf "%s: not reviewed, but must be read" (m :id))))
    (truthy? first-same))

  (def n (length entries))
  (def found (filter found? entries))
  (print (string/format "%d eligible entries; %d with matches; %d found." n
                        (count |(by-entry ($ :entry)) entries) (length found)))
  (share "all entries (F)" (length found) n)
  (each [c label] classes
    (share label (count |(= c ($ :class)) found) (count |(= c ($ :class)) entries)))
  (print "\nFound:")
  (each e found
    (def m (find |(= "same" ($ :decision)) (date-order (by-entry (e :entry)))))
    (print (string/format "  %-5s %-9s %s %s, %s" (e :entry) (e :class) (m :year)
                          (string/slice (m :author) 0 (min 30 (length (m :author)))) (m :match))))

  (def sal (tabseq [d :in (ev/read-tsv (string dir "/salutation-decisions.tsv"))] (d :id) d))
  (def texts @{})
  (def first-by-form @{})
  (each m (date-order (ev/read-tsv (string dir "/salutation-matches.tsv")))
    (def d (or (sal (m :id)) (errorf "%s: no salutation decision" (m :id))))
    (when (= "yes" (d :greeting))
      (put texts (m :text) true)
      (def form (if (string/find "morrow" (m :pattern)) "good morrow" "good night"))
      (unless (first-by-form form) (put first-by-form form m))))
  (print "\nSalutations: " (length texts) " texts dated 1594 or earlier with \"good morrow\" or \"good night\" as a greeting or farewell.")
  (eachp [form m] first-by-form
    (print (string/format "  earliest %s: %s %s, %s" form (m :year) (m :author) (m :match))))

  (spit (string dir "/chart.csv")
        (string "label,percent of entries\n"
                (string/join (seq [[c label] :in [[nil "All entries"] ;classes]]
                               (def es (if c (filter |(= c ($ :class)) entries) entries))
                               (def k (count |(index-of $ found) es))
                               (string label " (n=" (length es) ")," (/ (math/round (* 1000 (/ k (length es)))) 10)))
                             "\n")
                "\n"))
  (print "wrote " dir "/chart.csv"))
