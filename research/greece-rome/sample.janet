# Put the Greece-Rome matches not by Jonson in a random order fixed by the
# registered seed (1641) and write sample-order.txt, one match id per line.
# If there are more than 1,200, the analyst reads the first 1,200 in this
# order; otherwise all are read.
#
#   janet research/greece-rome/sample.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/greece-rome")
(def seed 1641)

(defn main [& _]
  (def ids (seq [m :in (ev/read-tsv (string dir "/matches.tsv")) :when (= "no" (m :jonson))] (m :id)))
  (def rng (math/rng seed))
  # Fisher-Yates.
  (loop [i :down-to [(- (length ids) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (ids i))
    (put ids i (ids j))
    (put ids j t))
  (spit (string dir "/sample-order.txt") (string (string/join ids "\n") "\n"))
  (print "wrote " (length ids) " match ids to " dir "/sample-order.txt"))
