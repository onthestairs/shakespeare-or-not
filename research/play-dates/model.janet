# The play-dates study: count the features, test the dating model on the
# other dramatists, then date Shakespeare's plays. Three steps, each
# committed before the next:
#
#   janet research/play-dates/model.janet count
#     reads the stylometry study's coded texts, by code only; writes counts.tsv
#   janet research/play-dates/model.janet control
#     reads the stylometry key and dates.tsv, and the training plays' counts
#     only; writes results/heldout.tsv, results/control.txt and
#     figures/authors.dots.csv
#   janet research/play-dates/model.janet predict
#     reads results/heldout.tsv, shakespeare.tsv and Shakespeare's counts;
#     writes results/shakespeare.tsv, results/score.txt and
#     figures/shakespeare.dots.csv
#
# (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/play-dates")
(def style "research/stylometry")
(def sh "Shakespeare")
(def penalties [1 3 10 30 100 300 1000 3000])
(def max-span 6)
(def min-plays 3)
(def death 1604)
(def a-bound 1598.07)

(defn- normalise [w]
  (->> (string/ascii-lower w) (string/replace-all "v" "u") (string/replace-all "j" "i")))

(defn- zeros [p] (array/new-filled p 0))

(defn- mean [xs] (/ (sum xs) (length xs)))

(defn- median [xs]
  (def s (sorted xs))
  (def n (length s))
  (if (odd? n) (s (div n 2)) (/ (+ (s (- (div n 2) 1)) (s (div n 2))) 2)))

(defn- nearest-rank [xs q]
  (def s (sorted xs))
  (s (- (math/ceil (* q (length s))) 1)))

(defn- line-fit
  "Least squares of ys on xs: [a b]."
  [xs ys]
  (def mx (mean xs))
  (def my (mean ys))
  (def b (/ (sum (map (fn [x y] (* (- x mx) (- y my))) xs ys)) (sum (map |(* (- $ mx) (- $ mx)) xs))))
  [(- my (* b mx)) b])

(defn- correlation [xs ys]
  (def mx (mean xs))
  (def my (mean ys))
  (/ (sum (map (fn [x y] (* (- x mx) (- y my))) xs ys))
     (math/sqrt (* (sum (map |(* (- $ mx) (- $ mx)) xs)) (sum (map |(* (- $ my) (- $ my)) ys))))))

(defn- ranks [xs]
  (def order (sort-by |(xs $) (range (length xs))))
  (def r (zeros (length xs)))
  (var i 0)
  (while (< i (length order))
    (var j i)
    (while (and (< (+ j 1) (length order)) (= (xs (order (+ j 1))) (xs (order i)))) (++ j))
    (loop [k :range-to [i j]] (put r (order k) (+ 1 (/ (+ i j) 2))))
    (set i (+ j 1)))
  r)

# ---- counting

(defn count-texts []
  (def fs (ev/read-tsv (string dir "/features.tsv")))
  (def index @{})
  (eachp [i f] fs (each s (string/split " " (f :spellings)) (put index s i)))
  (def codes (map |($ :code) (ev/read-tsv (string style "/codes.tsv"))))
  (def lines @[])
  (each c codes
    (def n (zeros (length fs)))
    (var words 0)
    (each w (string/split " " (string/replace-all "\n" " " (slurp (string style "/build/texts/" c ".txt"))))
      (unless (or (empty? w) (= w "|"))
        (++ words)
        (when-let [i (index (normalise w))] (put n i (+ 1 (n i))))))
    (array/push lines (string/join [c (string words) ;(map string n)] "\t")))
  (spit (string dir "/counts.tsv")
        (string (string/join ["code" "words" ;(map |($ :feature) fs)] "\t") "\n" (string/join lines "\n") "\n"))
  (printf "%d texts counted" (length codes)))

(defn- read-counts []
  (def [head & rows] (filter |(not (empty? $)) (string/split "\n" (slurp (string dir "/counts.tsv")))))
  (def out @{})
  (each r rows
    (def f (string/split "\t" r))
    (def words (scan-number (f 1)))
    (put out (f 0) (map |(/ (* 1000 (scan-number $)) words) (array/slice f 2))))
  out)

# ---- the plays and the model

(defn- training-plays
  "The training plays: by dramatists other than Shakespeare, in the main
  set, dated within max-span years."
  []
  (def dates (tabseq [r :in (ev/read-tsv (string dir "/dates.tsv"))] (r :unit) r))
  (seq [k :in (ev/read-tsv (string style "/key.tsv"))
        :when (and (= "main" (k :set)) (not= sh (k :author)))
        :let [d (or (dates (k :unit)) (errorf "no date for %s" (k :unit)))]
        :when (<= (- (scan-number (d :latest)) (scan-number (d :earliest))) max-span)]
    @{:code (k :code) :unit (k :unit) :author (k :author) :title (d :title) :year (scan-number (d :year))}))

(defn- model-features [kind]
  (def fs (ev/read-tsv (string dir "/features.tsv")))
  (seq [[i f] :pairs fs :when (or (= kind "check") (= "primary" (f :model)))] i))

(defn- standardiser
  "A function from a play's rates to its standardised features, by the
  means and standard deviations over the training plays."
  [rates train idx]
  (def p (length idx))
  (def cols (seq [i :in idx] (map |((rates ($ :code)) i) train)))
  (def ms (map mean cols))
  (def sds (seq [[k c] :pairs cols]
             (def v (math/sqrt (/ (sum (map |(* (- $ (ms k)) (- $ (ms k))) c)) (- (length c) 1))))
             (if (> v 0) v 1)))
  (fn [r] (seq [[k i] :pairs idx] (/ (- (r i) (ms k)) (sds k)))))

(defn- stats-of [plays p]
  (def sx (zeros p))
  (def sxy (zeros p))
  (def sxx (seq [_ :range [0 p]] (zeros p)))
  (var n 0)
  (var sy 0)
  (each pl plays
    (def x (pl :z))
    (def y (pl :year))
    (++ n)
    (+= sy y)
    (loop [i :range [0 p]]
      (def xi (x i))
      (put sx i (+ (sx i) xi))
      (put sxy i (+ (sxy i) (* xi y)))
      (def row (sxx i))
      (loop [j :range [0 p]] (put row j (+ (row j) (* xi (x j)))))))
  {:n n :sy sy :sx sx :sxy sxy :sxx sxx})

(defn- without
  "The total statistics less those of the given dramatists."
  [total by-author names p]
  (def sx (array/slice (total :sx)))
  (def sxy (array/slice (total :sxy)))
  (def sxx (map array/slice (total :sxx)))
  (var n (total :n))
  (var sy (total :sy))
  (each a names
    (def s (by-author a))
    (-= n (s :n))
    (-= sy (s :sy))
    (loop [i :range [0 p]]
      (put sx i (- (sx i) ((s :sx) i)))
      (put sxy i (- (sxy i) ((s :sxy) i)))
      (def row (sxx i))
      (def srow ((s :sxx) i))
      (loop [j :range [0 p]] (put row j (- (row j) (srow j))))))
  {:n n :sy sy :sx sx :sxy sxy :sxx sxx})

(defn- chol-solve [A b p]
  (def L (seq [_ :range [0 p]] (zeros p)))
  (loop [j :range [0 p]]
    (def Lj (L j))
    (var s ((A j) j))
    (loop [k :range [0 j]] (-= s (* (Lj k) (Lj k))))
    (def d (math/sqrt s))
    (put Lj j d)
    (loop [i :range [(+ j 1) p]]
      (def Li (L i))
      (var t ((A i) j))
      (loop [k :range [0 j]] (-= t (* (Li k) (Lj k))))
      (put Li j (/ t d))))
  (def z (zeros p))
  (loop [i :range [0 p]]
    (def Li (L i))
    (var t (b i))
    (loop [k :range [0 i]] (-= t (* (Li k) (z k))))
    (put z i (/ t (Li i))))
  (def x (zeros p))
  (loop [i :down-to [(- p 1) 0]]
    (var t (z i))
    (loop [k :range [(+ i 1) p]] (-= t (* ((L k) i) (x k))))
    (put x i (/ t ((L i) i))))
  x)

(defn- fit
  "Ridge fits to the statistics, one per penalty, the intercept unpenalised."
  [st p ls]
  (def n (st :n))
  (def m (map |(/ $ n) (st :sx)))
  (def my (/ (st :sy) n))
  (def A (seq [i :range [0 p]]
           (def r ((st :sxx) i))
           (seq [j :range [0 p]] (- (r j) (* n (m i) (m j))))))
  (def b (seq [i :range [0 p]] (- ((st :sxy) i) (* n (m i) my))))
  (seq [l :in ls]
    (def Al (seq [[i r] :pairs A] (def r2 (array/slice r)) (put r2 i (+ (r2 i) l)) r2))
    {:m m :my my :beta (chol-solve Al b p)}))

(defn- predict [model x]
  (var y (model :my))
  (def m (model :m))
  (def beta (model :beta))
  (loop [i :range [0 (length beta)]] (+= y (* (beta i) (- (x i) (m i)))))
  y)

(defn- choose-penalty
  "The penalty with the smallest squared error when each of the given
  dramatists is held out in turn, fitting to the rest of them."
  [total by-author plays-of outside authors p]
  (def sse (zeros (length penalties)))
  (each b authors
    (def models (fit (without total by-author [;outside b] p) p penalties))
    (each pl (plays-of b)
      (eachp [k mo] models
        (def e (- (predict mo (pl :z)) (pl :year)))
        (put sse k (+ (sse k) (* e e))))))
  (penalties (index-of (min ;sse) sse)))

(defn- setup [kind train rates]
  (def idx (model-features kind))
  (def p (length idx))
  (def z (standardiser rates train idx))
  (each pl train (put pl kind (z (rates (pl :code)))))
  (def authors (sorted (distinct (map |($ :author) train))))
  (def plays-of (fn [a] (seq [pl :in train :when (= a (pl :author))] (merge pl {:z (pl kind)}))))
  (def by-author (tabseq [a :in authors] a (stats-of (plays-of a) p)))
  (def total (stats-of (map |(merge $ {:z ($ kind)}) train) p))
  {:p p :z z :authors authors :plays-of plays-of :by-author by-author :total total})

# ---- the control

(defn- control-model [kind train rates]
  (def {:p p :authors authors :plays-of plays-of :by-author by-author :total total} (setup kind train rates))
  (def chosen @{})
  (each a authors
    (def others (filter |(not= $ a) authors))
    (def l (choose-penalty total by-author plays-of [a] others p))
    (put chosen a l)
    (def [mo] (fit (without total by-author [a] p) p [l]))
    (each pl (plays-of a)
      (put (find |(= (pl :code) ($ :code)) train) (keyword kind "-raw") (predict mo (pl :z))))
    (eprintf "%s: %s held out, penalty %d" kind a l))
  (each a authors
    (def others (filter |(not= a ($ :author)) train))
    (def [c0 c1] (line-fit (map |($ (keyword kind "-raw")) others) (map |($ :year) others)))
    (each pl (filter |(= a ($ :author)) train)
      (put pl (keyword kind "-cal") (+ c0 (* c1 (pl (keyword kind "-raw"))))))))

(defn- control-summary [kind train]
  (def cal (keyword kind "-cal"))
  (def errs (map |(- ($ cal) ($ :year)) train))
  (def authors (sorted (distinct (map |($ :author) train))))
  (def biases (seq [a :in authors
                    :let [ps (filter |(= a ($ :author)) train)]
                    :when (>= (length ps) min-plays)]
                [a (mean (map |(- ($ cal) ($ :year)) ps))]))
  (def m (nearest-rank (map |(math/abs ($ 1)) biases) 0.9))
  (def med (median (map math/abs errs)))
  {:median med :r (correlation (map |($ cal) train) (map |($ :year) train)) :biases biases :M m :p1 (<= med 6)})

(defn control []
  (def train (training-plays))
  (def rates (read-counts))
  (each kind ["primary" "check"] (control-model kind train rates))
  (os/mkdir (string dir "/results"))
  (os/mkdir (string dir "/figures"))
  (spit (string dir "/results/heldout.tsv")
        (string "unit\tauthor\ttitle\tyear\tprimary-raw\tprimary-cal\tcheck-raw\tcheck-cal\n"
                (string/join (seq [pl :in (sort-by |[($ :year) ($ :author) ($ :title)] train)]
                               (string/format "%s\t%s\t%s\t%d\t%.2f\t%.2f\t%.2f\t%.2f" (pl :unit) (pl :author) (pl :title) (pl :year)
                                              (pl :primary-raw) (pl :primary-cal) (pl :check-raw) (pl :check-cal))) "\n") "\n"))
  (def out @[])
  (array/push out (string/format "%d training plays by %d dramatists." (length train) (length (distinct (map |($ :author) train)))))
  (each kind ["primary" "check"]
    (def s (control-summary kind train))
    (array/push out ""
                (string/format "%s model: median absolute error %.1f years; correlation of calibrated prediction with year %.2f."
                               kind (s :median) (s :r))
                (string/format "M (90th percentile of absolute bias over %d dramatists with %d or more plays): %.1f years."
                               (length (s :biases)) min-plays (s :M))
                (string "Biases: " (string/join (map |(string/format "%s %+.1f" ;$) (s :biases)) "; ") "."))
    (when (= kind "primary") (array/push out (string "P1 " (if (s :p1) "holds" "fails") "."))))
  (defn mean-year [a] (mean (seq [pl :in train :when (= a (pl :author))] (pl :year))))
  (def authors (sort-by mean-year (distinct (map |($ :author) train))))
  (spit (string dir "/figures/authors.dots.csv")
        (string "Dramatist,Year,Kind\n"
                (string/join (catseq [a :in authors :let [ps (filter |(= a ($ :author)) train)]]
                               [(string/format "%s,%.1f,filled" a (mean (map |($ :year) ps)))
                                (string/format "%s,%.1f,open" a (mean (map |($ :primary-cal) ps)))]) "\n") "\n"))
  (spit (string dir "/results/control.txt") (string (string/join out "\n") "\n"))
  (print (string/join out "\n")))

# ---- the predictions for Shakespeare

(defn predict-shakespeare []
  (def train (training-plays))
  (def rates (read-counts))
  (def held (tabseq [r :in (ev/read-tsv (string dir "/results/heldout.tsv"))] (r :unit) r))
  (each pl train
    (def h (held (pl :unit)))
    (each k [:primary-raw :primary-cal :check-raw :check-cal] (put pl k (scan-number (h k)))))
  (def key (tabseq [k :in (ev/read-tsv (string style "/key.tsv"))] (k :unit) k))
  (def plays (ev/read-tsv (string dir "/shakespeare.tsv")))
  (def rows @{})
  (def out @[])
  (each kind ["primary" "check"]
    (def {:p p :z z :authors authors :plays-of plays-of :by-author by-author :total total} (setup kind train rates))
    (def l (choose-penalty total by-author plays-of [] authors p))
    (def [mo] (fit total p [l]))
    (def [c0 c1] (line-fit (map |($ (keyword kind "-raw")) train) (map |($ :year) train)))
    (defn date-of [unit] (+ c0 (* c1 (predict mo (z (rates ((key unit) :code)))))))
    (def s (control-summary kind train))
    (def M (s :M))
    (each r plays
      (unless (rows (r :unit)) (put rows (r :unit) @{}))
      (def row (rows (r :unit)))
      (put row kind (date-of (r :unit)))
      (unless (empty? (r :quarto)) (put row (keyword kind "-quarto") (date-of (r :quarto)))))
    (defn group-mean [g] (mean (seq [r :in plays :when (= g (r :group))] ((rows (r :unit)) kind))))
    (def A (group-mean "A"))
    (def L (group-mean "L"))
    (def s-excess (- A a-bound))
    (def lo (- L M))
    (def hi (- L (max s-excess (- M))))
    (def conv (map |(scan-number ($ :conventional)) plays))
    (def pred (map |((rows ($ :unit)) kind) plays))
    (def qs (seq [r :in plays :unless (empty? (r :quarto))] (- ((rows (r :unit)) kind) ((rows (r :unit)) (keyword kind "-quarto")))))
    (array/push out ""
                (string/format "%s model: penalty %d; calibration: year = %.1f + %.3f x prediction; M = %.1f; control median error %.1f%s."
                               kind l c0 c1 M (s :median) (if (= kind "primary") (string ", P1 " (if (s :p1) "holds" "fails")) ""))
                (string/format "Group A (14 plays, documented by a mean of %.2f): mean prediction %.1f, so s = %+.1f." a-bound A s-excess)
                (string/format "Group L (Coriolanus, Winter's Tale, Cymbeline, Tempest; conventionally 1609.25 on average): mean prediction %.1f." L)
                (string/format "Their true mean date, on the registered assumption, lies between %.1f and %.1f." lo hi))
    (def find-play (fn [t] (find |(= t ($ :title)) plays)))
    (array/push out (string/format "King Lear %.1f; Antony and Cleopatra %.1f."
                                   ((rows ((find-play "King Lear") :unit)) kind) ((rows ((find-play "Antony and Cleopatra") :unit)) kind)))
    (array/push out (string/format "Rank correlation with the conventional dates, 27 plays: %.2f." (correlation (ranks pred) (ranks conv))))
    (array/push out (string/format "Folio minus good quarto, 11 plays: mean %+.1f years (from %+.1f to %+.1f)." (mean qs) (min ;qs) (max ;qs)))
    (when (= kind "primary")
      (array/push out
        (cond
          (not (s :p1)) "Outcome: P1 fails, so the language of the plays cannot settle the question at this precision. #40 is unchanged."
          (> s-excess M) "Outcome: s is greater than M, so the assumption fails and the question cannot be settled at this precision. #40 is unchanged."
          (> lo death) "Outcome: the lower bound is later than 1604; at least one late play was written after Oxford's death. #40 stays negligible."
          (<= hi death) "Outcome: the upper bound is 1604 or earlier; the late plays read as written by 1604. #40 is raised to weak."
          "Outcome: the interval includes 1604, so the language of the plays cannot settle the question at this precision. #40 is unchanged."))))
  (spit (string dir "/results/shakespeare.tsv")
        (string "title\tconventional\tgroup\tprimary\tcheck\tprimary-quarto\tcheck-quarto\n"
                (string/join (seq [r :in plays :let [row (rows (r :unit))]]
                               (string/format "%s\t%s\t%s\t%.1f\t%.1f\t%s\t%s" (r :title) (r :conventional) (r :group) (row "primary") (row "check")
                                              (if-let [q (row :primary-quarto)] (string/format "%.1f" q) "")
                                              (if-let [q (row :check-quarto)] (string/format "%.1f" q) ""))) "\n") "\n"))
  (spit (string dir "/figures/shakespeare.dots.csv")
        (string "Play,Year,Kind\n"
                (string/join (catseq [r :in plays]
                               [(string/format "%s,%s,filled" (r :title) (r :conventional))
                                (string/format "%s,%.1f,open" (r :title) ((rows (r :unit)) "primary"))]) "\n") "\n"))
  (def text (string (string/join (array/slice out 1) "\n") "\n"))
  (spit (string dir "/results/score.txt") text)
  (print text))

(defn main [_ step]
  (case step
    "count" (count-texts)
    "control" (control)
    "predict" (predict-shakespeare)
    (error "step must be count, control or predict")))
