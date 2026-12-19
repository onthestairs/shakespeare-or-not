# Read key.tsv and the results of analyse.janet; compute the registered
# measures M1-M6 for every setting, place the test plays, and judge the
# predictions P1-P10 at the primary setting (and, for comparison, at the
# others). Writes results/score.txt and chart.csv.
#
#   janet research/stylometry/score.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/stylometry")
(def settings [100 200 300 500 1000 2000])
(def primary 500)
(def seed 1623)
(def shuffles 10000)
(def sh "Shakespeare")

(def out @[])
(defn- say [& xs] (array/push out (string ;xs)))
(defn- pct [k n] (if (= n 0) "-" (string/format "%.1f%%" (* 100 (/ k n)))))

(defn- shuffle! [arr rng]
  (loop [i :down-to [(- (length arr) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (arr i))
    (put arr i (arr j))
    (put arr j t))
  arr)

(defn- choose2 [x] (/ (* x (- x 1)) 2))

(defn- ari
  "Adjusted Rand index between two labellings of the same items (arrays)."
  [xs ys]
  (def cells @{}) (def as @{}) (def bs @{})
  (for i 0 (length xs)
    (def k [(xs i) (ys i)])
    (put cells k (+ 1 (get cells k 0)))
    (put as (xs i) (+ 1 (get as (xs i) 0)))
    (put bs (ys i) (+ 1 (get bs (ys i) 0))))
  (def index (sum (map choose2 (values cells))))
  (def sa (sum (map choose2 (values as))))
  (def sb (sum (map choose2 (values bs))))
  (def expected (/ (* sa sb) (choose2 (length xs))))
  (/ (- index expected) (- (/ (+ sa sb) 2) expected)))

(defn- cut
  "Cluster of each leaf after all but the last k-1 merges."
  [leaves merges k]
  (def parent @{})
  (defn find [x] (if-let [p (parent x)] (find p) x))
  (each m (array/slice merges 0 (- (length merges) (- k 1)))
    (put parent (m :a) (m :merged))
    (put parent (m :b) (m :merged)))
  (map find leaves))

(defn- smallest-containing
  "Size of the first cluster formed that contains every leaf in targets."
  [leaves merges targets]
  (def members (tabseq [l :in leaves] l @[l]))
  (var found nil)
  (each m merges
    (unless found
      (def ms (array/concat @[] (members (m :a)) (members (m :b))))
      (put members (m :merged) ms)
      (when (all |(index-of $ ms) targets) (set found ms))))
  found)

(defn main [& _]
  (def key (tabseq [r :in (ev/read-tsv (string dir "/key.tsv"))] (r :code) r))
  (def by-unit (tabseq [r :in (values key)] (r :unit) r))
  (defn author [code] ((key code) :author))
  (def nn (ev/read-tsv (string dir "/results/nn.tsv")))
  (def merges-all (ev/read-tsv (string dir "/results/merges.tsv")))
  (def main-codes (sorted (seq [r :in (values key) :when (= "main" (r :set))] (r :code))))
  (def authors (distinct (map author main-codes)))
  (def k (length authors))
  (def sh-codes (filter |(= sh (author $)) main-codes))
  (def judged @{})

  (each n settings
    (def ns (string n))
    (def plays (tabseq [r :in nn :when (= ns (r :n)) :when (= "play" (r :kind))] (r :item) (r :nearest)))
    (def secs (seq [r :in nn :when (= ns (r :n)) :when (= "section" (r :kind))] r))
    (def merges (seq [r :in merges-all :when (= ns (r :n))] r))
    (def primary? (= n primary))
    (say "\n==== n = " ns " most frequent words" (if primary? " (primary setting)" "") " ====")

    # M1, M2: nearest neighbours in the main set.
    (def same (filter |(= (author $) (author (plays $))) main-codes))
    (def m1 (/ (length same) (length main-codes)))
    (def sh-same (filter |(= sh (author (plays $))) sh-codes))
    (def m2 (/ (length sh-same) (length sh-codes)))
    (say (string/format "M1 nearest play by the same author: %d/%d = %s" (length same) (length main-codes) (pct (length same) (length main-codes))))
    (say (string/format "M2 Shakespeare's plays nearest Shakespeare: %d/%d = %s" (length sh-same) (length sh-codes) (pct (length sh-same) (length sh-codes))))
    (def by-author
      (sort (seq [a :in authors
                  :let [cs (filter |(= a (author $)) main-codes)]]
              [a (count |(= a (author (plays $))) cs) (length cs)])
            (fn [[a x xn] [b y yn]] (if (= (/ x xn) (/ y yn)) (< a b) (> (/ x xn) (/ y yn))))))
    (say "   by author: " (string/join (seq [[a x xn] :in by-author] (string/format "%s %d/%d" a x xn)) ", "))
    (when primary?
      (spit (string dir "/chart.csv")
            (string "label,percent\n"
                    (string/join (seq [[a x xn] :in by-author] (string/format "%s,%.0f" a (* 100 (/ x xn)))) "\n") "\n")))
    (def misses (seq [c :in main-codes :unless (= (author c) (author (plays c)))]
                  (string/format "%s (%s) -> %s (%s)" ((key c) :title) (author c) ((key (plays c)) :title) (author (plays c)))))
    (say "   plays nearest another author: " (length misses))
    (when primary? (each m misses (say "     " m)))

    # M3: Marlowe and Shakespeare.
    (def m3 (seq [c :in main-codes
                  :when (or (and (= "Marlowe" (author c)) (= sh (author (plays c))))
                            (and (= sh (author c)) (= "Marlowe" (author (plays c)))))]
              (string/format "%s -> %s" ((key c) :title) ((key (plays c)) :title))))
    (say "M3 Marlowe-Shakespeare nearest neighbours: " (if (empty? m3) "none" (string/join m3 "; ")))
    (say "   Marlowe's plays nearest: " (string/join (seq [c :in main-codes :when (= "Marlowe" (author c))] (author (plays c))) ", "))

    # M5: Ward's clusters.
    (def clusters (cut main-codes merges k))
    (def labels (map author main-codes))
    (def m5 (ari clusters labels))
    (def sh-cluster (smallest-containing main-codes merges sh-codes))
    (def others (filter |(not= sh (author $)) sh-cluster))
    (say (string/format "M5 Ward, %d clusters: adjusted Rand index %.3f" k m5))
    (say (string/format "   smallest cluster with all %d Shakespeare plays: %d plays, %d by others%s"
                        (length sh-codes) (length sh-cluster) (length others)
                        (if (and primary? (not (empty? others)))
                          (string " (" (string/join (map |(string (author $)) others) ", ") ")") "")))

    # M4: shuffles of the author labels.
    (def rng (math/rng seed))
    (def shuffled (array ;labels))
    (def index (tabseq [[i c] :pairs main-codes] c i))
    (var beat1 0) (var beat2 0) (var beat5 0)
    (for _ 0 shuffles
      (shuffle! shuffled rng)
      (var s1 0) (var s2 0) (var s2n 0)
      (eachp [i c] main-codes
        (def other (shuffled (index (plays c))))
        (when (= (shuffled i) other) (++ s1))
        (when (= sh (shuffled i)) (++ s2n) (when (= sh other) (++ s2))))
      (when (>= (/ s1 (length main-codes)) m1) (++ beat1))
      (when (>= (/ s2 s2n) m2) (++ beat2))
      (when (>= (ari clusters shuffled) m5) (++ beat5)))
    (say (string/format "M4 shuffles (of %d) equalling or beating M1: %d; M2: %d; M5: %d" shuffles beat1 beat2 beat5))

    # M6: sections.
    (def main-secs (filter |(= "main" ((key ($ :play)) :set)) secs))
    (def sec-same (count |(= (author ($ :play)) (author ($ :nearest))) main-secs))
    (def sh-secs (filter |(= sh (author ($ :play))) main-secs))
    (def sh-sec-same (count |(= sh (author ($ :nearest))) sh-secs))
    (say (string/format "M6 sections nearest a section by the same author: %d/%d = %s; Shakespeare's: %d/%d = %s"
                        sec-same (length main-secs) (pct sec-same (length main-secs))
                        sh-sec-same (length sh-secs) (pct sh-sec-same (length sh-secs))))

    # Test plays.
    (def test-secs (filter |(= "test" ((key ($ :play)) :set)) secs))
    (defn placed [unit] (author (plays ((by-unit unit) :code))))
    (defn sec-authors [unit]
      (def code ((by-unit unit) :code))
      (map |(author ($ :nearest))
           (sort-by |(scan-number (last (string/split "." ($ :item)))) (filter |(= code ($ :play)) test-secs))))
    (when primary?
      (say "\nTest plays: whole play nearest, then each section in order")
      (each r (sort-by |(string ($ :author) ($ :unit)) (filter |(= "test" ($ :set)) (values key)))
        (say (string/format "  %-9s %-40s [%s] -> %s | %s" (r :unit) (string/slice (r :title) 0 (min 40 (length (r :title))))
                            (r :author) (placed (r :unit)) (string/join (sec-authors (r :unit)) ", ")))))

    (def quartos (seq [r :in (values key) :when (= "Shakespeare (good quarto)" (r :author))] (r :unit)))
    (def apocrypha ["A12023" "A11262" "A11265" "A21136" "A41993" "A57763" "A68278" "A21328" "A13358"])
    (defn has [unit a] (index-of a (sec-authors unit)))
    (def p
      [["P1" (>= m1 0.8)]
       ["P2" (>= m2 0.9)]
       ["P3" (empty? m3)]
       ["P4" (and (= 0 beat1) (= 0 beat2))]
       ["P5" (>= (count |(= sh (placed $)) quartos) 9)]
       ["P6" (all |(= sh (placed $)) ["A11954#4" "A11954#12" "A11954#31"])]
       ["P7" (truthy? (and (has "A11954#24" "Fletcher") (has "A00969" "Fletcher") (has "A00969" sh)
                           (has "A11954#29" "Middleton") (has "A11954#27" "Peele")))]
       ["P8" (all |(= "Middleton" (placed $)) ["A11264" "A12030" "A13843"])]
       ["P9" (<= (count |(= sh (placed $)) apocrypha) 1)]
       ["P10" (and (= "Marlowe" (placed "A07023")) (not= "Marlowe" (placed "A49479")))]])
    (say (string/format "Good quartos nearest Shakespeare: %d/%d; apocrypha nearest Shakespeare: %d/%d"
                        (count |(= sh (placed $)) quartos) (length quartos)
                        (count |(= sh (placed $)) apocrypha) (length apocrypha)))
    (put judged n p)
    (say "Predictions: " (string/join (seq [[name ok] :in p] (string name (if ok " holds" " fails"))) ", ")))

  (say "\n==== Predictions by setting ====")
  (say (string/format "%-5s %s" "" (string/join (map |(string/format "%6d" $) settings))))
  (eachp [i [name _]] (judged primary)
    (say (string/format "%-5s %s" name (string/join (seq [n :in settings] (string/format "%6s" (if (((judged n) i) 1) "holds" "fails")))))))
  (spit (string dir "/results/score.txt") (string (string/join out "\n") "\n"))
  (print (string/join out "\n")))
