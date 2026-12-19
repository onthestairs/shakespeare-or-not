# For each name with more than 300 matches, draw the registered random
# sample of 300 (seed 1623). Writes sample.txt: the ids of every match to be
# checked, all matches of the other names included.
#
#   janet research/hyphenation/sample.janet   (from the project root)

(def dir "research/hyphenation")
(def seed 1623)
(def limit 300)

(defn main [& _]
  (def by-name @{})
  (def order @[])
  (each l (array/slice (string/split "\n" (slurp (string dir "/matches.tsv"))) 1)
    (unless (empty? l)
      (def [id _ _ name] (string/split "\t" l))
      (unless (by-name name) (put by-name name @[]) (array/push order name))
      (array/push (by-name name) id)))
  (def rng (math/rng seed))
  (def out @[])
  (each name order
    (def ids (array/slice (by-name name)))
    (when (> (length ids) limit)
      # Fisher-Yates, then keep the first 300 in corpus order.
      (loop [i :down-to [(- (length ids) 1) 1]]
        (def j (math/rng-int rng (+ i 1)))
        (def t (ids i))
        (put ids i (ids j))
        (put ids j t))
      (def keep (tabseq [id :in (array/slice ids 0 limit)] id true))
      (put by-name name (filter keep (by-name name)))
      (eprint name ": sampled " limit " of " (length ids)))
    (array/concat out (by-name name)))
  (spit (string dir "/sample.txt") (string (string/join out "\n") "\n"))
  (print "wrote " (length out) " ids to " dir "/sample.txt"))
