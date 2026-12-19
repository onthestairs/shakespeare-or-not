# Put the candidates addressed to peers in a random order fixed by the
# registered seed (1594) and write sample-order.txt, one id per line. The
# analyst codes in this order until 150 eligible dedications are coded.
#
#   janet research/dedications/sample.janet   (from the project root)

(import ../ever-living/summarise :as tsv)

(def dir "research/dedications")
(def seed 1594)

(defn main [& _]
  (def ids (seq [r :in (tsv/read-tsv (string dir "/candidates.tsv")) :when (= "yes" (r :peer))] (r :id)))
  (def rng (math/rng seed))
  # Fisher-Yates.
  (loop [i :down-to [(- (length ids) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (ids i))
    (put ids i (ids j))
    (put ids j t))
  (spit (string dir "/sample-order.txt") (string (string/join ids "\n") "\n"))
  (print "wrote " (length ids) " ids to " dir "/sample-order.txt"))
