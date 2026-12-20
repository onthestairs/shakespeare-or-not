# Write the data for the study page's figure. Added after the result was
# reported.
#
# Writes, in figures/:
#   works.bars.csv  the matches naming each work, by its name, as school reading
#
#   janet research/latin-sources/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/latin-sources")
(def names [["L1" "Plautus Menaechmi"] ["L2" "Plautus Amphitruo"] ["L3" "Plautus Mostellaria"]
            ["L4" "Ovid Fasti"] ["L5" "Ovid Metamorphoses"] ["L6" "Ovid Amores"] ["L7" "Juvenal Satires"]])

(defn main [& _]
  (def codes (ev/read-tsv (string dir "/codes.tsv")))
  (os/mkdir (string dir "/figures"))
  (spit (string dir "/figures/works.bars.csv")
        (string "label,count\n"
                (string/join (seq [[w name] :in names]
                               (string name "," (count |(and (= "work" ($ :code)) (= w ($ :work))) codes)))
                             "\n")
                "\n"))
  (print "figure written"))
