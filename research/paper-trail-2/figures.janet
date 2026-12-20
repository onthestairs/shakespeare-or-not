# Write the data for the study page's figure. Added after the result was
# reported.
#
# Writes, in figures/:
#   ranks.bars.csv  Shakespeare's rank under each search and window
#
#   janet research/paper-trail-2/figures.janet   (from the project root)

(def dir "research/paper-trail-2")

(defn- rank-in [path key]
  (def s (slurp path))
  (def m (peg/match ~(* (thru ,key) (<- :d+)) s))
  (scan-number (first m)))

(defn main [& _]
  (os/mkdir (string dir "/figures"))
  (spit (string dir "/figures/ranks.bars.csv")
        (string "label,rank\n"
                "First search (registered window)," (rank-in "research/paper-trail/results/summary.txt" "rank ") "\n"
                "Corrected search (registered window)," (rank-in (string dir "/results/summary.txt") "Shakespeare: rank ") "\n"
                "Corrected search (career window)," (rank-in (string dir "/results/summary.txt") "career window: rank ") "\n"))
  (print "figure written"))
