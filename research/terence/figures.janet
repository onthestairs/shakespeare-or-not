# Write the data for the study page's figure. Added after the result was
# reported.
#
# Writes, in figures/:
#   funnel.bars.csv  from all the mentions of Terence found to the
#                    comparisons that recall the story
#
#   janet research/terence/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/terence")

(defn main [& _]
  (def codes (ev/read-tsv (string dir "/codes.tsv")))
  (def matches (tabseq [k :in ["s1" "s2" "s3"] r :in (ev/read-tsv (string dir "/" k ".tsv"))] (r :id) r))
  (def comps (filter |(= "yes" ($ :comparison)) codes))
  (def writers (distinct (mapcat |(map string/trim (string/split ";" ($ :writer))) comps)))
  (def tellings (distinct (seq [r :in codes :when (= "yes" (r :story))] ((matches (r :id)) :text))))
  (os/mkdir (string dir "/figures"))
  (spit (string dir "/figures/funnel.bars.csv")
        (string
         (string/join
          (map |(string/join (map string $) ",")
               [["label" "count"]
                ["Mentions of Terence (S3)" (length (ev/read-tsv (string dir "/s3.tsv")))]
                ["Matches read in the three searches" (length codes)]
                ["Texts telling the story of Scipio and Laelius" (length tellings)]
                ["Passages comparing a modern writer with Terence" (length comps)]
                ["Modern writers so compared (M)" (length writers)]
                ["Comparisons that recall the story (X)" (count |(= "yes" ($ :story)) comps)]])
          "\n")
         "\n"))
  (print "figure written"))
