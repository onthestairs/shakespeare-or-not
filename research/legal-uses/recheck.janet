# After every match on the reading sheet has been read, draw 100 of them
# (seed 1623) and write them to a second sheet without the first readings,
# to be read again.
#
# Writes recheck.tsv: number, term, context, and an empty column legal.
#
#   janet research/legal-uses/recheck.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/legal-uses")
(def seed 1623)
(def n 100)

(defn main [& _]
  (def sheet (ev/read-tsv (string dir "/sheet.tsv")))
  (def unread (count |(not (index-of ($ :legal) ["yes" "no"])) sheet))
  (when (> unread 0) (errorf "%d matches are not yet read" unread))
  (def rows (array ;sheet))
  (def rng (math/rng seed))
  (loop [i :down-to [(- (length rows) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def x (rows i)) (put rows i (rows j)) (put rows j x))
  (spit (string dir "/recheck.tsv")
        (string "id\tterm\tbefore\tfrom\tlegal\n"
                (string/join (seq [r :in (array/slice rows 0 n)]
                               (string/join [(r :id) (r :term) (r :before) (r :from) ""] "\t")) "\n") "\n"))
  (print n " matches -> " dir "/recheck.tsv"))
