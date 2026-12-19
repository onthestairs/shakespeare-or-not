# Recompute the distances between the main-set plays at the primary setting,
# as analyse.janet computes them, and write the data for two figures. Added
# after the result was reported. Before writing anything it checks that every
# play's nearest neighbour agrees with results/nn.tsv.
#
# Writes, in figures/:
#   authors-tree.tree.csv  the 30 dramatists clustered by the mean distance
#                          between their plays (average linkage), with the
#                          mean distance among each dramatist's own plays
#   plays-map.scatter.csv  the first two principal components of the plays'
#                          z-score vectors
#
#   janet research/stylometry/distances.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/stylometry")
(def n 500)
(def sh "Shakespeare")

# Plays labelled on the map: Marlowe's five, and Shakespeare's one miss.
(def labelled
  {"A07004" "Tamburlaine" "A07018" "Edward II" "A07009" "Doctor Faustus"
   "A07003" "Massacre at Paris" "A06991" "Jew of Malta" "A11954#11" "The Shrew"})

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

(defn- top-eigen
  "The largest eigenvalue and its eigenvector of the symmetric matrix m, by
  power iteration from a fixed start."
  [m]
  (def k (length m))
  (var v (seq [i :range [0 k]] (+ 1 (/ i k))))
  (var value 0)
  (repeat 1000
    (def w (seq [row :in m] (dot row v)))
    (def len (math/sqrt (dot w w)))
    (set value len)
    (set v (map |(/ $ len) w)))
  # Fix the sign so that the largest entry is positive.
  (def big (reduce (fn [a x] (if (> (math/abs x) (math/abs a)) x a)) 0 v))
  [value (if (< big 0) (map - v) v)])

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

  # The map: principal components of the centred unit vectors, from the
  # matrix of their inner products.
  (def cmeans (seq [k :range [0 n]] (/ (sum (seq [v :in vecs] (v k))) m)))
  (def centred (seq [v :in vecs] (seq [k :range [0 n]] (- (v k) (cmeans k)))))
  (def gram (seq [a :in centred] (seq [b :in centred] (dot a b))))
  (def trace (sum (seq [i :range [0 m]] ((gram i) i))))
  (def [l1 v1] (top-eigen gram))
  (def deflated (seq [i :range [0 m]] (seq [j :range [0 m]] (- ((gram i) j) (* l1 (v1 i) (v1 j))))))
  (def [l2 v2] (top-eigen deflated))
  (def share (* 100 (/ (+ l1 l2) trace)))
  (def points
    (seq [[i c] :pairs main-codes]
      (def a (author c))
      (def unit ((key c) :unit))
      [(string/format "%.4f" (* (v1 i) (math/sqrt l1))) (string/format "%.4f" (* (v2 i) (math/sqrt l2)))
       (cond (= a sh) "filled" (= a "Marlowe") "square" "grey")
       (get labelled unit "")]))
  (spit (string dir "/figures/plays-map.scatter.csv")
        (string "x,y,marker,label\n"
                ",,filled,Shakespeare\n,,square,Marlowe\n,,grey,Other dramatists\n"
                (string/join (map |(string/join $ ",") points) "\n") "\n"))
  (print (string/format "first two components hold %.1f%% of the variance; wrote %s/figures" share dir)))
