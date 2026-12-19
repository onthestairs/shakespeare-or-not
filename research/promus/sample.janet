# Put the Promus entry numbers 1-1655 in a random order fixed by the
# registered seed (1883) and write sample-order.txt, one number per line.
# The analyst reads the entries in this order until 80 are eligible.
#
#   janet research/promus/sample.janet   (from the project root)

(def dir "research/promus")
(def seed 1883)
(def entries 1655)

(defn main [& _]
  (def ids (range 1 (+ entries 1)))
  (def rng (math/rng seed))
  # Fisher-Yates.
  (loop [i :down-to [(- (length ids) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (ids i))
    (put ids i (ids j))
    (put ids j t))
  (spit (string dir "/sample-order.txt") (string (string/join (map string ids) "\n") "\n"))
  (print "wrote " (length ids) " entry numbers to " dir "/sample-order.txt"))
