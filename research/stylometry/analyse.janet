# Count the words of every coded play written by prepare.janet and, for each
# registered number of most frequent words, compute cosine Delta between
# plays and between 5,000-word sections; find nearest neighbours; and cluster
# the main set by Ward's method. Works on codes only: it never reads key.tsv.
#
# Writes:
#   results/words.txt     the 2,000 most frequent words of the main set, in order
#   results/names.txt     the words left out as names
#   results/nn.tsv        n, kind, item, play, nearest, distance
#                         kind "play": a play and its nearest main-set play
#                         kind "section": a section, its play, and the nearest
#                         main-set section of another play (main-set sections)
#                         or the nearest main-set play (test-set sections)
#   results/merges.tsv    n, step, a, b, merged, height (Ward's method, main set)
#
#   janet research/stylometry/analyse.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/stylometry")
(def settings [100 200 300 500 1000 2000])
(def section-words 5000)
(def min-remainder 2500)
(def always-capitalised ["i" "o"])

(defn- capital? [w] (let [c (w 0)] (<= (chr "A") c (chr "Z"))))

(defn- read-play
  "Words of a play in order, lower-cased, and the counts used for the name rule."
  [code caps totals]
  (def words @[])
  (each line (string/split "\n" (slurp (string dir "/build/texts/" code ".txt")))
    (var initial true)
    (each w (string/split " " line)
      (cond
        (empty? w) nil
        (= w "|") (set initial true)
        (do
          (def lw (string/ascii-lower w))
          (array/push words lw)
          (when (and caps (not initial))
            (put totals lw (+ 1 (get totals lw 0)))
            (when (capital? w) (put caps lw (+ 1 (get caps lw 0)))))
          (set initial false)))))
  words)

(defn- counts [words &opt from to]
  (def c @{})
  (for i (or from 0) (or to (length words))
    (def w (words i))
    (put c w (+ 1 (get c w 0))))
  c)

(defn- sections
  "Start and end indices of the 5,000-word sections of a play."
  [n]
  (def full (math/floor (/ n section-words)))
  (def rem (- n (* full section-words)))
  (cond
    (= full 0) [[0 n]]
    (>= rem min-remainder) (seq [i :range [0 (+ full 1)]] [(* i section-words) (min n (* (+ i 1) section-words))])
    (seq [i :range [0 full]] [(* i section-words) (if (= i (- full 1)) n (* (+ i 1) section-words))])))

(defn- rel-freqs [c total features]
  (seq [w :in features] (/ (get c w 0) total)))

(defn- unit-z
  "z-scores against the main-set means and deviations, scaled to unit length."
  [v means sds]
  (def z (seq [i :range [0 (length v)]] (/ (- (v i) (means i)) (sds i))))
  (def len (math/sqrt (sum (map |(* $ $) z))))
  (map |(/ $ len) z))

(defn- dot [a b]
  (var s 0)
  (for i 0 (length a) (+= s (* (a i) (b i))))
  s)

(defn- delta [a b] (- 1 (dot a b)))

(defn- nearest
  "Index into candidates of the nearest to v, skipping any for which skip? is true."
  [v candidates skip?]
  (var best nil)
  (var best-d math/inf)
  (eachp [j c] candidates
    (unless (skip? j)
      (def d (delta v c))
      (when (< d best-d) (set best j) (set best-d d))))
  [best best-d])

(defn- ward
  "Merges of Ward's method on a distance matrix (Lance-Williams update)."
  [names dist]
  (def m (length names))
  (def d (seq [i :range [0 m]] (array ;(dist i))))
  (def size (array/new-filled m 1))
  (def labels (array ;names))
  (def active (array/new-filled m true))
  (def merges @[])
  (for step 1 m
    (var bi nil) (var bj nil) (var bd math/inf)
    (for i 0 m
      (when (active i)
        (for j (+ i 1) m
          (when (and (active j) (< ((d i) j) bd))
            (set bi i) (set bj j) (set bd ((d i) j))))))
    (def merged (string/format "N%03d" step))
    (array/push merges [step (labels bi) (labels bj) merged bd])
    (def ni (size bi))
    (def nj (size bj))
    (for k 0 m
      (when (and (active k) (not= k bi) (not= k bj))
        (def nk (size k))
        (def new (/ (+ (* (+ ni nk) ((d bi) k)) (* (+ nj nk) ((d bj) k)) (- (* nk bd)))
                    (+ ni nj nk)))
        (put (d bi) k new)
        (put (d k) bi new)))
    (put size bi (+ ni nj))
    (put labels bi merged)
    (put active bj false))
  merges)

(defn main [& _]
  (def codes (ev/read-tsv (string dir "/codes.tsv")))
  (def main-codes (seq [c :in codes :when (= "main" (c :set))] (c :code)))
  (def test-codes (seq [c :in codes :when (= "test" (c :set))] (c :code)))
  (def caps @{})
  (def totals @{})
  (def words (tabseq [c :in main-codes] c (read-play c caps totals)))
  (each c test-codes (put words c (read-play c nil nil)))

  (def names (sorted (seq [[w t] :pairs totals
                           :when (> (* 2 (get caps w 0)) t)
                           :unless (index-of w always-capitalised)]
                       w)))
  (def name? (tabseq [w :in names] w true))
  (def pooled @{})
  (each c main-codes
    (eachp [w k] (counts (words c))
      (unless (name? w) (put pooled w (+ k (get pooled w 0))))))
  (def ranked (sort (pairs pooled) (fn [[a x] [b y]] (if (= x y) (< a b) (> x y)))))
  (def top (map first (array/slice ranked 0 (min (max ;settings) (length ranked)))))
  (os/mkdir (string dir "/results"))
  (spit (string dir "/results/words.txt") (string (string/join top "\n") "\n"))
  (spit (string dir "/results/names.txt") (string (string/join names "\n") "\n"))

  (def play-counts (tabseq [c :in (keys words)] c (counts (words c))))
  (def secs (seq [c :in (sorted (keys words))
                  [i [a b]] :pairs (sections (length (words c)))]
              {:id (string c "." (+ i 1)) :play c :counts (counts (words c) a b) :total (- b a)}))

  (def nn-rows @["n\tkind\titem\tplay\tnearest\tdistance"])
  (def merge-rows @["n\tstep\ta\tb\tmerged\theight"])
  (each n settings
    (def features (array/slice top 0 n))
    (def raw (tabseq [c :in (keys words)] c (rel-freqs (play-counts c) (length (words c)) features)))
    (def means (seq [i :range [0 n]] (/ (sum (seq [c :in main-codes] ((raw c) i))) (length main-codes))))
    (def sds (seq [i :range [0 n]]
               (math/sqrt (/ (sum (seq [c :in main-codes] (let [x (- ((raw c) i) (means i))] (* x x))))
                             (length main-codes)))))
    (def vec (tabseq [c :in (keys words)] c (unit-z (raw c) means sds)))
    (def main-vecs (map vec main-codes))

    (eachp [i c] main-codes
      (def [j d] (nearest (vec c) main-vecs |(= $ i)))
      (array/push nn-rows (string/format "%d\tplay\t%s\t%s\t%s\t%.6f" n c c (main-codes j) d)))
    (each c test-codes
      (def [j d] (nearest (vec c) main-vecs (fn [_] false)))
      (array/push nn-rows (string/format "%d\tplay\t%s\t%s\t%s\t%.6f" n c c (main-codes j) d)))

    (def main-set (tabseq [c :in main-codes] c true))
    (def sec-vecs (tabseq [s :in secs] (s :id) (unit-z (rel-freqs (s :counts) (s :total) features) means sds)))
    (def main-secs (filter |(main-set ($ :play)) secs))
    (def main-sec-vecs (map |(sec-vecs ($ :id)) main-secs))
    (each s secs
      (if (main-set (s :play))
        (let [[j d] (nearest (sec-vecs (s :id)) main-sec-vecs |(= (s :play) ((main-secs $) :play)))]
          (array/push nn-rows (string/format "%d\tsection\t%s\t%s\t%s\t%.6f" n (s :id) (s :play) ((main-secs j) :play) d)))
        (let [[j d] (nearest (sec-vecs (s :id)) main-vecs (fn [_] false))]
          (array/push nn-rows (string/format "%d\tsection\t%s\t%s\t%s\t%.6f" n (s :id) (s :play) (main-codes j) d)))))

    (def dist (seq [a :in main-vecs] (seq [b :in main-vecs] (delta a b))))
    (each [step a b merged h] (ward main-codes dist)
      (array/push merge-rows (string/format "%d\t%d\t%s\t%s\t%s\t%.6f" n step a b merged h)))
    (print (string/format "n = %d done" n)))

  (spit (string dir "/results/nn.tsv") (string (string/join nn-rows "\n") "\n"))
  (spit (string dir "/results/merges.tsv") (string (string/join merge-rows "\n") "\n"))
  (print (string/format "%d main plays, %d test plays, %d sections, %d names left out; wrote %s/results"
                        (length main-codes) (length test-codes) (length secs) (length names) dir)))
