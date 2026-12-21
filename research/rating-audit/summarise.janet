# Read R1's and R2's ratings and the current ratings, adopt a rating for each
# argument by the registered rule (agreement, or else the higher of the two),
# and compute the registered measures.
#
# Writes:
#   ratings.tsv          argument, category, current, r1, r2, adopted
#   results/summary.txt  the measures
#
#   janet research/rating-audit/summarise.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/rating-audit")
(def scale ["negligible" "weak" "moderate" "strong"])
(defn- level [r] (or (index-of r scale) (error (string "not on the scale: " r))))

# Arguments whose ratings the review's complaints named in STUDY.txt
# criticised: A1, A2, A3, A5, A11, A14, A29, S2, S3, S6, S9, S11, S12, S17, S18.
(def criticised [1 5 8 9 11 12 13 14 18 23 27 33 34 40 49 57 67 72])

(defn- header [n]
  (def text (slurp (string/format "arguments/%03d.txt" n)))
  (def head (string/slice text 0 (string/find "\n\n" text)))
  (tabseq [l :in (string/split "\n" head) :let [i (string/find ": " l)]]
    (string/slice l 0 i) (string/slice l (+ i 2))))

(defn- read-rater [r]
  (tabseq [row :in (ev/read-tsv (string dir "/" r ".tsv"))]
    (scan-number (row :argument)) (string/ascii-lower (string/trim (row :rating)))))

(defn- kappa
  "Cohen's kappa with linear weights on the four-point scale."
  [pairs]
  (def k 4)
  (def n (length pairs))
  (defn w [i j] (- 1 (/ (math/abs (- i j)) (- k 1))))
  (def po (/ (sum (map (fn [[a b]] (w a b)) pairs)) n))
  (def pa (seq [i :range [0 k]] (/ (count |(= i ($ 0)) pairs) n)))
  (def pb (seq [i :range [0 k]] (/ (count |(= i ($ 1)) pairs) n)))
  (def pe (sum (seq [i :range [0 k] j :range [0 k]] (* (w i j) (pa i) (pb j)))))
  (/ (- po pe) (- 1 pe)))

(defn- moves [rows key]
  (def up (count |(> (level ($ key)) (level ($ :current))) rows))
  (def down (count |(< (level ($ key)) (level ($ :current))) rows))
  [up (- (length rows) up down) down])

(defn main [& _]
  (def r1 (read-rater "r1"))
  (def r2 (read-rater "r2"))
  (def ns (sorted (keys r1)))
  (assert (deep= ns (sorted (keys r2))) "the raters rated different arguments")
  (def rows
    (seq [n :in ns]
      (def h (header n))
      (def a (r1 n))
      (def b (r2 n))
      {:n n :category (h "Category") :current (h "Strength") :r1 a :r2 b
       :adopted (scale (max (level a) (level b)))
       :lower (scale (min (level a) (level b)))}))
  (def out @[])
  (defn line [& xs] (array/push out (string ;xs)))
  (defn dist [key] (string/join (seq [s :in scale] (string/format "%s %d" s (count |(= s ($ key)) rows))) ", "))
  (def agree (count |(= ($ :r1) ($ :r2)) rows))
  (line (string/format "%d arguments rated." (length rows)))
  (line "Current:  " (dist :current))
  (line "R1:       " (dist :r1))
  (line "R2:       " (dist :r2))
  (line "Adopted:  " (dist :adopted))
  (line "")
  (line (string/format "R1 and R2 agree on %d of %d (%.1f%%); weighted kappa %.2f."
                       agree (length rows) (* 100 (/ agree (length rows)))
                       (kappa (map |[(level ($ :r1)) (level ($ :r2))] rows))))
  (line (string/format "R1 and R2 differ by two steps or more on %d."
                       (count |(>= (math/abs (- (level ($ :r1)) (level ($ :r2)))) 2) rows)))
  (line "")
  (def [u s d] (moves rows :adopted))
  (line (string/format "Adopted against current: %d rise, %d stay, %d fall." u s d))
  (def [u s d] (moves rows :lower))
  (line (string/format "Had the lower rating been adopted: %d rise, %d stay, %d fall." u s d))
  (def crit (filter |(index-of ($ :n) criticised) rows))
  (def [u s d] (moves crit :adopted))
  (line (string/format "The %d arguments whose ratings the review criticised: %d rise, %d stay, %d fall." (length crit) u s d))
  (line "")
  (line "By category (rise, stay, fall):")
  (each c (sorted (distinct (map |($ :category) rows)))
    (def [u s d] (moves (filter |(= c ($ :category)) rows) :adopted))
    (line (string/format "  %s: %d, %d, %d" c u s d)))
  (line "")
  (line "Changed:")
  (each r rows
    (unless (= (r :adopted) (r :current))
      (line (string/format "  #%d %s -> %s (R1 %s, R2 %s)" (r :n) (r :current) (r :adopted) (r :r1) (r :r2)))))
  (os/mkdir (string dir "/results"))
  (spit (string dir "/results/summary.txt") (string (string/join out "\n") "\n"))
  (spit (string dir "/ratings.tsv")
        (string "argument\tcategory\tcurrent\tr1\tr2\tadopted\n"
                (string/join (seq [r :in rows] (string/join [(string (r :n)) (r :category) (r :current) (r :r1) (r :r2) (r :adopted)] "\t")) "\n")
                "\n"))
  (print (string/join out "\n")))
