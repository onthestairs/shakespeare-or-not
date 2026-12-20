# Write the data for the study page's figure. Added after the result was
# reported; the breakdown by decade was not registered.
#
# Writes, in figures/:
#   decades.lines.csv  the share of each decade's classified occurrences
#                      whose referent is divine, abstract, or a person;
#                      it prints the number of occurrences in each decade
#
#   janet research/ever-living/figures.janet   (from the project root)

(import ./summarise :as ev)

(def dir "research/ever-living")
(def series [["Divine" ["divine"]] ["Abstract" ["abstract"]] ["A person (living or dead)" ["dead person" "living person"]]])
(def counted ["divine" "abstract" "dead person" "living person" "unclear"])

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

(defn main [& _]
  (def year (tabseq [r :in (ev/read-tsv (string dir "/matches.tsv"))] (r :id) (scan-number (r :year))))
  (def rows (filter |(index-of ($ :class) counted) (ev/read-tsv (string dir "/classifications.tsv"))))
  # 1650, the last year searched, goes with the 1640s.
  (defn decade [r] (min 1640 (* 10 (math/floor (/ (year (r :id)) 10)))))
  (def decades (sorted (distinct (map decade rows))))
  (defn decade-label [d] (if (= d 1640) "1640–50" (string d "s")))
  (os/mkdir (string dir "/figures"))
  (spit-csv "decades.lines.csv" "Decade,Referent,Percent of occurrences"
            (seq [[s classes] :in series
                  d :in decades
                  :let [xs (filter |(= d (decade $)) rows)
                        k (count |(index-of ($ :class) classes) xs)]]
              [(decade-label d) s (string/format "%.0f" (* 100 (/ k (length xs))))]))
  (print (string/join (seq [d :in decades] (string/format "%s %d" (decade-label d) (count |(= d (decade $)) rows))) ", "))
  (print "wrote " dir "/figures"))
