# Put matches.tsv in a random order fixed by the registered seed (1609) and
# write sample-order.txt, one match id per line. The analyst classifies in
# this order until 400 adjectival occurrences have been classified, which
# gives a random sample of 400 of them.
#
#   janet research/ever-living/sample.janet   (from the project root)

(def dir "research/ever-living")
(def seed 1609)

(defn main [& _]
  (def ids (seq [l :in (array/slice (string/split "\n" (slurp (string dir "/matches.tsv"))) 1)
                 :unless (empty? l)]
             (first (string/split "\t" l))))
  (def rng (math/rng seed))
  # Fisher-Yates.
  (loop [i :down-to [(- (length ids) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (ids i))
    (put ids i (ids j))
    (put ids j t))
  (spit (string dir "/sample-order.txt") (string (string/join ids "\n") "\n"))
  (print "wrote " (length ids) " ids to " dir "/sample-order.txt"))
