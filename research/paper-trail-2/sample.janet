# For each playwright, put the texts with candidates in a random order fixed
# by the registered seed (1600), and choose the texts to read: all of them if
# there are 40 or fewer, and otherwise the first 40 in the order. In each
# text chosen, the first ten candidates are read.
#
# Writes read.tsv: the candidates to read, with the order of their text.
#
#   janet research/paper-trail-2/sample.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/paper-trail-2")
(def seed 1600)
(def limit 40)
(def per-text 10)

(defn main [& _]
  (def rng (math/rng seed))
  (def rows (ev/read-tsv (string dir "/candidates.tsv")))
  (def writers (distinct (map |($ :writer) (ev/read-tsv "research/elegies/roster.tsv"))))
  (def out @"writer\torder\ttext\tid\n")
  (each w writers
    (def mine (filter |(= w ($ :writer)) rows))
    (unless (empty? mine)
      (def texts (distinct (map |($ :text) mine)))
      # Fisher-Yates.
      (loop [i :down-to [(- (length texts) 1) 1]]
        (def j (math/rng-int rng (+ i 1)))
        (def t (texts i))
        (put texts i (texts j))
        (put texts j t))
      (def chosen (array/slice texts 0 (min limit (length texts))))
      (eachp [k t] chosen
        (def ids (map |($ :id) (filter |(= t ($ :text)) mine)))
        (each id (array/slice ids 0 (min per-text (length ids)))
          (buffer/push out (string/join [w (string (+ k 1)) t id] "\t") "\n")))
      (print w ": " (length texts) " texts with candidates, " (length chosen) " to read")))
  (spit (string dir "/read.tsv") out))
