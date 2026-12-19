# Recompute the distances between the main-set plays at the primary setting,
# as analyse.janet computes them, and write the data for the tree of
# dramatists. Added after the result was reported. Before writing anything it checks that every
# play's nearest neighbour agrees with results/nn.tsv.
#
# Writes, in figures/:
#   authors-tree.tree.csv  the 30 dramatists clustered by the mean distance
#                          between their plays (average linkage), with the
#                          mean distance among each dramatist's own plays
#
#   janet research/stylometry/distances.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/stylometry")
(def n 500)

(defn- words-of
  "Lower-cased words of a coded text, as analyse.janet reads them."
  [code]
  (def out @[])
  (each line (string/split "\n" (slurp (string dir "/build/texts/" code ".txt")))
    (each w (string/split " " line)
      (unless (or (empty? w) (= w "|")) (array/push out (string/ascii-lower w)))))
  out)

(defn- dot [a b]
  (var s 0)
  (for i 0 (length a) (+= s (* (a i) (b i))))
  s)

(defn main [& _]
  (def key (tabseq [r :in (ev/read-tsv (string dir "/key.tsv"))] (r :code) r))
  (defn author [code] ((key code) :author))
  (def main-codes (seq [r :in (ev/read-tsv (string dir "/codes.tsv")) :when (= "main" (r :set))] (r :code)))
  (def features (array/slice (filter |(not (empty? $)) (string/split "\n" (slurp (string dir "/results/words.txt")))) 0 n))

  # Relative frequencies, z-scores and unit vectors, as in analyse.janet.
  (def raw (seq [c :in main-codes]
             (def ws (words-of c))
             (def counts @{})
             (each w ws (put counts w (+ 1 (get counts w 0))))
             (seq [f :in features] (/ (get counts f 0) (length ws)))))
  (def m (length main-codes))
  (def means (seq [i :range [0 n]] (/ (sum (seq [r :in raw] (r i))) m)))
  (def sds (seq [i :range [0 n]] (math/sqrt (/ (sum (seq [r :in raw] (let [x (- (r i) (means i))] (* x x)))) m))))
  (def vecs (seq [r :in raw]
              (def z (seq [i :range [0 n]] (/ (- (r i) (means i)) (sds i))))
              (def len (math/sqrt (dot z z)))
              (map |(/ $ len) z)))
  (def dist (seq [a :in vecs] (seq [b :in vecs] (- 1 (dot a b)))))

  # The check against the committed nearest neighbours.
  (def committed (tabseq [r :in (ev/read-tsv (string dir "/results/nn.tsv"))
                          :when (= (string n) (r :n)) :when (= "play" (r :kind))]
                   (r :item) (r :nearest)))
  (eachp [i c] main-codes
    (var best nil) (var best-d math/inf)
    (for j 0 m
      (when (and (not= i j) (< ((dist i) j) best-d)) (set best j) (set best-d ((dist i) j))))
    (unless (= (main-codes best) (committed c))
      (errorf "%s: nearest %s, but results/nn.tsv has %s" c (main-codes best) (committed c))))
  (print "all " m " nearest neighbours agree with results/nn.tsv")
  (os/mkdir (string dir "/figures"))

  # The tree: average linkage over play pairs, starting from the authors.
  (def authors (distinct (map author main-codes)))
  (def members (tabseq [a :in authors] a (seq [[i c] :pairs main-codes :when (= a (author c))] i)))
  (defn mean-between [xs ys]
    (/ (sum (seq [x :in xs y :in ys] ((dist x) y))) (* (length xs) (length ys))))
  (def rows @[])
  (each a authors
    (def xs (members a))
    (def within (/ (sum (seq [x :in xs y :in xs :when (< x y)] ((dist x) y))) (/ (* (length xs) (- (length xs) 1)) 2)))
    (def nearest-other (min ;(seq [b :in authors :unless (= a b)] (mean-between xs (members b)))))
    (when (>= within nearest-other)
      (print (string/format "%s: own plays %.3f apart, but %.3f from the nearest other dramatist" a within nearest-other)))
    (array/push rows [a "" "" (string/format "%.4f" within)]))
  (def active (array ;authors))
  (var step 0)
  (while (> (length active) 1)
    (var best nil) (var best-d math/inf)
    (for i 0 (length active)
      (for j (+ i 1) (length active)
        (def d (mean-between (members (active i)) (members (active j))))
        (when (< d best-d) (set best [i j]) (set best-d d))))
    (def [i j] best)
    (++ step)
    (def node (string "m" step))
    (put members node (array/concat @[] (members (active i)) (members (active j))))
    (array/push rows [node (active i) (active j) (string/format "%.4f" best-d)])
    (array/remove active j)
    (put active i node))
  (spit (string dir "/figures/authors-tree.tree.csv")
        (string "Node,Left,Right,Mean distance (cosine Delta)\n"
                (string/join (map |(string/join $ ",") rows) "\n") "\n"))
  (print "wrote " dir "/figures/authors-tree.tree.csv"))
