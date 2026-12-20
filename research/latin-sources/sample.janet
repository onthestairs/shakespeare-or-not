# Put the S2 matches for each work in a random order fixed by the registered
# seed (1594), and write the ids to be read to s2-read.txt: for each work, all
# its matches if there are 100 or fewer, and otherwise the first 100 in the
# order. All S1 matches are read, so S1 needs no order.
#
#   janet research/latin-sources/sample.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/latin-sources")
(def seed 1594)
(def limit 100)

(defn main [& _]
  (def rng (math/rng seed))
  (def rows (ev/read-tsv (string dir "/s2.tsv")))
  (def out @[])
  (each w ["L1" "L2" "L3" "L4" "L5" "L6" "L7"]
    (def ids (seq [r :in rows :when (= w (r :work))] (r :id)))
    # Fisher-Yates.
    (loop [i :down-to [(- (length ids) 1) 1]]
      (def j (math/rng-int rng (+ i 1)))
      (def t (ids i))
      (put ids i (ids j))
      (put ids j t))
    (def read (array/slice ids 0 (min limit (length ids))))
    (array/concat out read)
    (print w ": " (length ids) " matches, " (length read) " to read"))
  (spit (string dir "/s2-read.txt") (string (string/join out "\n") "\n")))
