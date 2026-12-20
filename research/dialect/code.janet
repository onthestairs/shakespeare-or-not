# Give the 203 plays new random codes (seed 1582), and copy the texts
# prepared by the legal-vocabulary study under them. That study's codes, and
# the stylometry study's behind them, have keys the analyst has seen, so they
# are replaced. This script reads no author or title.
#
# Writes:
#   build/texts/<code>.txt  the play's spoken words, as prepared by the
#                           legal-vocabulary study
#   codes.tsv               the new codes, in order
#   key.tsv                 new code and legal-vocabulary code: read only by
#                           score.janet
#
#   janet research/dialect/code.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/dialect")
(def from "research/legal-vocabulary")
(def seed 1582)

(defn- shuffle! [arr rng]
  # Fisher-Yates.
  (loop [i :down-to [(- (length arr) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (arr i))
    (put arr i (arr j))
    (put arr j t))
  arr)

(defn main [& _]
  (def old (map |($ :code) (ev/read-tsv (string from "/codes.tsv"))))
  (shuffle! old (math/rng seed))
  (os/mkdir (string dir "/build"))
  (os/mkdir (string dir "/build/texts"))
  (def pairs (seq [[i c] :pairs old] [(string/format "W%03d" (+ i 1)) c]))
  (each [new c] pairs
    (spit (string dir "/build/texts/" new ".txt") (slurp (string from "/build/texts/" c ".txt"))))
  (spit (string dir "/codes.tsv") (string "code\n" (string/join (map first pairs) "\n") "\n"))
  (spit (string dir "/key.tsv")
        (string "code\tlegal-vocabulary\n" (string/join (map |(string/join $ "\t") pairs) "\n") "\n"))
  (print (length pairs) " plays coded"))
