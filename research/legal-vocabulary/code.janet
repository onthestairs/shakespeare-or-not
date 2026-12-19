# Give the stylometry study's main-set plays new random codes (seed 1618), and
# copy their prepared texts under the new codes. The stylometry codes, whose
# key the analyst has seen, are replaced so that the counts cannot be read
# against it. This script reads no author or title.
#
# Writes:
#   build/texts/<code>.txt  the play's spoken words, as prepared by the
#                           stylometry study
#   codes.tsv               the new codes, in order
#   key.tsv                 new code and stylometry code: read only by score.janet
#
#   janet research/legal-vocabulary/code.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/legal-vocabulary")
(def from "research/stylometry")
(def seed 1618)

(defn- shuffle! [arr rng]
  # Fisher-Yates.
  (loop [i :down-to [(- (length arr) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (arr i))
    (put arr i (arr j))
    (put arr j t))
  arr)

(defn main [& _]
  (def old (seq [r :in (ev/read-tsv (string from "/codes.tsv")) :when (= "main" (r :set))] (r :code)))
  (shuffle! old (math/rng seed))
  (os/mkdir (string dir "/build"))
  (os/mkdir (string dir "/build/texts"))
  (def pairs (seq [[i c] :pairs old] [(string/format "L%03d" (+ i 1)) c]))
  (each [new c] pairs
    (spit (string dir "/build/texts/" new ".txt") (slurp (string from "/build/texts/" c ".txt"))))
  (spit (string dir "/codes.tsv") (string "code\n" (string/join (map first pairs) "\n") "\n"))
  (spit (string dir "/key.tsv")
        (string "code\tstylometry\n" (string/join (map |(string/join $ "\t") pairs) "\n") "\n"))
  (print (length pairs) " plays coded"))
