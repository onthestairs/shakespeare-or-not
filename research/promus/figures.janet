# Write the data for the study page's figures. Added after the result was
# reported; the figures show the decisions already reported.
#
# Writes, in figures/:
#   found.bars.csv        each Promus entry found in print by another writer
#                         before 1595, with the year of the earliest match
#                         judged the same, as years before 1595
#   salutations.bars.csv  the matches of "good morrow" and "good night" that
#                         are greetings or farewells, by decade
#
#   janet research/promus/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/promus")

# Short names for the entries found, by entry number.
(def short-names
  {"285" "as … as is"
   "1404" "O the …!"
   "36" "Homo sum (Terence)"
   "254" "Fidelis sermo (1 Timothy)"
   "239" "Vos adoratis quod nescitis (John)"
   "5" "Credidi propter quod (Psalm 116)"
   "987" "Omne tulit punctum (Horace)"
   "489" "A cat may look on a king"
   "288" "I object"
   "730" "To draw off the dregs"
   "1005" "Musa mihi causas (Virgil)"
   "1017" "Causas nequiquam nectis (Virgil)"
   "521" "The Danaids' sieve (Erasmus)"
   "20" "Sat patriae Priamoque datum (Virgil)"
   "89" "A stone set without foil"
   "270" "In my paternoster"
   "134" "She is bright"})

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

(defn main [& _]
  (def matches (tabseq [r :in (ev/read-tsv (string dir "/matches.tsv"))] (r :id) r))
  (def first-year @{})
  (each d (ev/read-tsv (string dir "/decisions.tsv"))
    (when (= "same" (d :decision))
      (def m (matches (d :id)))
      (def e (first (string/split "-" (m :pattern))))
      (def y (scan-number (m :year)))
      (put first-year e (min y (get first-year e y)))))
  (os/mkdir (string dir "/figures"))
  (spit-csv "found.bars.csv" "label,years in print before 1595"
            (seq [e :in (sort-by |[(first-year $) (scan-number $)] (keys first-year))]
              [(string/format "%s (%d)" (or (short-names e) (errorf "no short name for entry %s" e)) (first-year e))
               (- 1595 (first-year e))]))

  (def years (tabseq [r :in (ev/read-tsv (string dir "/salutation-matches.tsv"))] (r :id) (scan-number (r :year))))
  (def decades @{})
  (each d (ev/read-tsv (string dir "/salutation-decisions.tsv"))
    (when (= "yes" (d :greeting))
      (def dec (* 10 (math/floor (/ (years (d :id)) 10))))
      (put decades dec (+ 1 (get decades dec 0)))))
  (spit-csv "salutations.bars.csv" "label,greetings"
            (seq [d :in (sorted (keys decades))]
              # The search ends in 1594.
              [(if (= d 1590) "1590–94" (string d "s")) (decades d)]))
  (print "wrote " dir "/figures"))
