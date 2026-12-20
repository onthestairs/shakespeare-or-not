# Put the matches of each search in a random order fixed by the registered
# seed (1610), and write the ids to be read, in that order, to s1-read.txt,
# s2-read.txt and s3-read.txt: S1 up to 600, S2 up to 400, S3 200.
#
#   janet research/terence/sample.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/terence")
(def seed 1610)
(def limits {:s1 600 :s2 400 :s3 200})

(defn main [& _]
  (def rng (math/rng seed))
  (each k [:s1 :s2 :s3]
    (def ids (map |($ :id) (ev/read-tsv (string dir "/" k ".tsv"))))
    # Fisher-Yates.
    (loop [i :down-to [(- (length ids) 1) 1]]
      (def j (math/rng-int rng (+ i 1)))
      (def t (ids i))
      (put ids i (ids j))
      (put ids j t))
    (def read (array/slice ids 0 (min (limits k) (length ids))))
    (spit (string dir "/" k "-read.txt") (string (string/join read "\n") "\n"))
    (print k ": " (length ids) " matches, " (length read) " to read")))
