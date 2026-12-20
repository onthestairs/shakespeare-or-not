# Our own studies: research/<id>/STUDY.txt (a record like an argument file:
# header, then == Question ==, == Prediction ==, == Method ==, == Result ==)
# and an optional research/<id>/chart.csv of "label,value" rows. Figures for
# the study page are in research/<id>/figures/: <name>.svg, drawn by hand, or
# <name>.<kind>.csv, drawn by figure-svg below, where kind is grid, strips,
# histogram, tree, lines, dots or bars. STUDY.txt places each with a line "figure: <name> | <caption>".

(import ./text)

(defn- parse-csv
  "Rows of [label value] from label,value lines; the first line is a header.
  The label is everything before the last comma, so it may contain commas."
  [s]
  (def rows @[])
  (eachp [i line] (string/split "\n" s)
    (def line (string/trim line))
    (when (and (> i 0) (not (empty? line)))
      (def j (last (string/find-all "," line)))
      (unless j (errorf "chart.csv: no comma in %q" line))
      (def v (scan-number (string/trim (string/slice line (+ j 1)))))
      (unless v (errorf "chart.csv: non-numeric value in %q" line))
      (array/push rows [(string/trim (string/slice line 0 j)) v])))
  rows)

(def figure-kinds ["grid" "strips" "histogram" "tree" "lines" "dots" "bars"])

(defn- parse-table
  "Header and rows of a CSV file whose fields contain no commas or quotes."
  [s file]
  (def lines (filter |(not (empty? $)) (map string/trim (string/split "\n" s))))
  (def header (string/split "," (first lines)))
  (def rows (map |(map string/trim (string/split "," $)) (array/slice lines 1)))
  (each r rows
    (unless (= (length r) (length header))
      (errorf "%s: %d fields where the header has %d: %q" file (length r) (length header) (string/join r ","))))
  {:header header :rows rows})

(defn- load-figures
  "Table of figure name -> {:kind :svg} or {:kind :header :rows}."
  [dir]
  (def figures @{})
  (when (os/stat dir)
    (each f (sort (os/dir dir))
      (def path (string dir "/" f))
      (def parts (string/split "." f))
      (cond
        (and (= 2 (length parts)) (= "svg" (parts 1)))
        (put figures (parts 0) {:kind "svg" :svg (slurp path)})
        (and (= 3 (length parts)) (= "csv" (parts 2)) (index-of (parts 1) figure-kinds))
        (put figures (parts 0) (merge {:kind (parts 1)} (parse-table (slurp path) path)))
        (errorf "%s: a figure must be <name>.svg or <name>.<%s>.csv" path (string/join figure-kinds "|")))))
  figures)

(defn load-studies
  "Table of study id -> {:id :header :sections :chart :figures}."
  []
  (def studies @{})
  (when (os/stat "research")
    (each id (sort (os/dir "research"))
      (def dir (string "research/" id))
      (def path (string dir "/STUDY.txt"))
      (when (and (= :directory (os/stat dir :mode)) (os/stat path))
        (def [h body] (text/split-record (slurp path)))
        (def csv (string dir "/chart.csv"))
        (put studies id
             {:id id :header h
              :sections (text/parse-sections body "Summary")
              :chart (when (os/stat csv) (parse-csv (slurp csv)))
              :figures (load-figures (string dir "/figures"))}))))
  studies)

(defn- esc [s]
  (->> (string s)
       (string/replace-all "&" "&amp;")
       (string/replace-all "<" "&lt;")
       (string/replace-all ">" "&gt;")))

(defn svg
  "A black-and-white horizontal bar chart of [label value] rows."
  [rows &opt title]
  (def bar-h 20)
  (def gap 8)
  # Wide enough for the longest label, at about 7px a character.
  (def label-w (max 230 (+ 8 (* 7 (max 0 ;(map |(length (string ($ 0))) rows))))))
  (def plot-w 300)
  (def top (if title 30 8))
  (def width (+ label-w plot-w 70))
  (def height (+ top (* (length rows) (+ bar-h gap)) 4))
  (def most (max 1 ;(map last rows)))
  (def out @"")
  (buffer/push out
    (string/format "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %d %d\" width=\"%d\" height=\"%d\" font-family=\"Times New Roman, Times, serif\" font-size=\"14\">\n"
                   width height width height)
    "<rect width=\"100%\" height=\"100%\" fill=\"#fff\"/>\n")
  (when title
    (buffer/push out (string/format "<text x=\"0\" y=\"18\" font-weight=\"bold\">%s</text>\n" (esc title))))
  (eachp [i [label v]] rows
    (def y (+ top (* i (+ bar-h gap))))
    (def w (* plot-w (/ v most)))
    (buffer/push out
      (string/format "<text x=\"%d\" y=\"%g\" text-anchor=\"end\">%s</text>\n" (- label-w 8) (+ y 15) (esc label))
      (string/format "<rect x=\"%d\" y=\"%d\" width=\"%g\" height=\"%d\" fill=\"#000\"/>\n" label-w y w bar-h)
      (string/format "<text x=\"%g\" y=\"%g\">%s</text>\n" (+ label-w w 6) (+ y 15) (string v))))
  (buffer/push out (string/format "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"#000\"/>\n"
                                  label-w (- top 2) label-w (- height 2)))
  (buffer/push out "</svg>\n")
  (string out))

# Figures share the bar chart's look: black and white, Times, 14px labels.

(defn- svg-open [width height]
  (string/format "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %g %g\" width=\"%g\" height=\"%g\" font-family=\"Times New Roman, Times, serif\" font-size=\"14\">\n<rect width=\"100%%\" height=\"100%%\" fill=\"#fff\"/>\n"
                 width height width height))

(defn- grey
  "Fill for a share from 0 (white) to 1 (black), and the text colour on it."
  [share]
  (def v (math/round (* 255 (- 1 share))))
  [(string/format "rgb(%d,%d,%d)" v v v) (if (> share 0.5) "#fff" "#000")])

(defn- distinct-in-order [xs]
  (def seen @{})
  (seq [x :in xs :unless (seen x) :after (put seen x true)] x))

(defn- svg-grid
  "Rows row,column,count: a square table of counts, each cell shaded by its
  share of the row's total, with the diagonal outlined. The header names the
  axes."
  [{:header header :rows rows}]
  (def names (distinct-in-order (array/concat (map first rows) (map |($ 1) rows))))
  (def count-of (tabseq [[r c v] :in rows] [r c] (scan-number v)))
  (def row-total (tabseq [n :in names] n (sum (seq [m :in names] (get count-of [n m] 0)))))
  (def cell 20)
  (def label-w 130)
  (def top 120)
  (def m (length names))
  (def width (+ label-w (* m cell) 60))
  (def height (+ top (* m cell) 34))
  (def out @"")
  (buffer/push out (svg-open width height))
  (buffer/push out (string/format "<text x=\"%g\" y=\"16\" text-anchor=\"middle\" font-style=\"italic\">%s</text>\n"
                                  (+ label-w (/ (* m cell) 2)) (esc (header 1))))
  (eachp [j n] names
    (def x (+ label-w (* j cell) (/ cell 2) 4))
    (buffer/push out (string/format "<text transform=\"translate(%g %d) rotate(-60)\" font-size=\"12\">%s</text>\n" x (- top 4) (esc n))))
  (eachp [i r] names
    (def y (+ top (* i cell)))
    (buffer/push out (string/format "<text x=\"%d\" y=\"%g\" text-anchor=\"end\" font-size=\"12\">%s</text>\n" (- label-w 6) (+ y 14) (esc r)))
    (eachp [j c] names
      (def x (+ label-w (* j cell)))
      (def v (get count-of [r c] 0))
      (def share (if (> (row-total r) 0) (/ v (row-total r)) 0))
      (def [fill ink] (grey share))
      (buffer/push out (string/format "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" fill=\"%s\" stroke=\"#bbb\" stroke-width=\"0.5\"/>\n" x y cell cell fill))
      (when (> v 0)
        (buffer/push out (string/format "<text x=\"%g\" y=\"%g\" text-anchor=\"middle\" font-size=\"10\" fill=\"%s\">%s</text>\n"
                                        (+ x (/ cell 2)) (+ y 14) ink (string v))))))
  (eachp [i _] names
    (buffer/push out (string/format "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" fill=\"none\" stroke=\"#000\" stroke-width=\"1.5\"/>\n"
                                    (+ label-w (* i cell)) (+ top (* i cell)) cell cell)))
  (buffer/push out (string/format "<text x=\"%g\" y=\"%g\" text-anchor=\"middle\" font-style=\"italic\">%s</text>\n"
                                  (+ label-w (/ (* m cell) 2)) (+ top (* m cell) 24) (esc (string (header 0) " (rows)"))))
  (buffer/push out "</svg>\n")
  (string out))

(defn- svg-strips
  "Rows label,section,text,shade: for each label a row of boxes, one per
  section in order, showing the text on a fill of the given shade (0 white,
  1 black). A row with an empty section is a group heading."
  [{:rows rows}]
  (def lines @[])
  (each [label section text shade] rows
    (if (empty? section)
      (array/push lines {:heading label})
      (do
        (def prev (last lines))
        (if (and prev (= label (prev :label)))
          (array/push (prev :boxes) [text (scan-number shade)])
          (array/push lines {:label label :boxes @[[text (scan-number shade)]]})))))
  (def box-w 78)
  (def box-h 20)
  (def gap 3)
  (def label-w 230)
  (def most (max 1 ;(map |(length (get $ :boxes [])) lines)))
  (def width (+ label-w (* most (+ box-w gap)) 10))
  (var y 4)
  (def body @"")
  (each l lines
    (if (l :heading)
      (do
        (+= y 12)
        (buffer/push body (string/format "<text x=\"0\" y=\"%g\" font-weight=\"bold\">%s</text>\n" (+ y 14) (esc (l :heading))))
        (+= y (+ box-h gap)))
      (do
        (buffer/push body (string/format "<text x=\"%d\" y=\"%g\" text-anchor=\"end\">%s</text>\n" (- label-w 8) (+ y 15) (esc (l :label))))
        (eachp [k [text shade]] (l :boxes)
          (def x (+ label-w (* k (+ box-w gap))))
          (def [fill ink] (grey shade))
          (buffer/push body
            (string/format "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" fill=\"%s\" stroke=\"#000\" stroke-width=\"0.75\"/>\n" x y box-w box-h fill)
            (string/format "<text x=\"%g\" y=\"%g\" text-anchor=\"middle\" font-size=\"12\" fill=\"%s\">%s</text>\n" (+ x (/ box-w 2)) (+ y 14) ink (esc text))))
        (+= y (+ box-h gap)))))
  (string (svg-open width (+ y 4)) body "</svg>\n"))

(defn- svg-histogram
  "Rows x,count,label: bars of the given counts over bins starting at x, and
  a marked vertical line at each x whose label is not empty (its count may
  be empty). The header names the axes. The axis is marked in tens, or in
  ones when the data span 12 or less."
  [{:header header :rows rows}]
  (def bins (seq [[x c l] :in rows :when (empty? l)] [(scan-number x) (scan-number c)]))
  (def marks (seq [[x c l] :in rows :unless (empty? l)] [(scan-number x) l]))
  (def xs (sorted (map first bins)))
  (def bin-w (if (> (length xs) 1) (min ;(seq [i :range [1 (length xs)]] (- (xs i) (xs (- i 1))))) 1))
  (def lo (min ;(map first bins) ;(map first marks)))
  (def hi (max ;(map |(+ (first $) bin-w) bins) ;(map first marks)))
  (def step (if (> (- hi lo) 12) 10 1))
  (def x-min (* step (math/floor (/ lo step))))
  (def x-max (* step (math/ceil (/ hi step))))
  (def c-max (max 1 ;(map last bins)))
  (def left 60)
  (def plot-w 480)
  (def plot-h 200)
  (def top 40)
  (def width (+ left plot-w 20))
  (def height (+ top plot-h 50))
  (defn px [x] (+ left (* plot-w (/ (- x x-min) (- x-max x-min)))))
  (defn py [c] (+ top (- plot-h (* plot-h (/ c c-max)))))
  (def out @"")
  (buffer/push out (svg-open width height))
  (each [x c] bins
    (buffer/push out (string/format "<rect x=\"%g\" y=\"%g\" width=\"%g\" height=\"%g\" fill=\"#000\"/>\n"
                                    (px x) (py c) (- (px (+ x bin-w)) (px x)) (- (+ top plot-h) (py c)))))
  (buffer/push out
    (string/format "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"#000\"/>\n" left (+ top plot-h) (+ left plot-w) (+ top plot-h))
    (string/format "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"#000\"/>\n" left top left (+ top plot-h)))
  (loop [t :range-to [x-min x-max step]]
    (buffer/push out
      (string/format "<line x1=\"%g\" y1=\"%d\" x2=\"%g\" y2=\"%d\" stroke=\"#000\"/>\n" (px t) (+ top plot-h) (px t) (+ top plot-h 5))
      (string/format "<text x=\"%g\" y=\"%d\" text-anchor=\"middle\" font-size=\"12\">%d</text>\n" (px t) (+ top plot-h 18) t)))
  (each c [0 c-max]
    (buffer/push out (string/format "<text x=\"%d\" y=\"%g\" text-anchor=\"end\" font-size=\"12\">%d</text>\n" (- left 6) (+ (py c) 4) c)))
  (each [x l] marks
    (buffer/push out
      (string/format "<line x1=\"%g\" y1=\"%d\" x2=\"%g\" y2=\"%d\" stroke=\"#000\" stroke-width=\"2\" stroke-dasharray=\"6 3\"/>\n" (px x) (- top 8) (px x) (+ top plot-h))
      (string/format "<text x=\"%g\" y=\"%d\" text-anchor=\"end\">%s</text>\n" (- (px x) 6) (- top 12) (esc l))))
  (buffer/push out
    (string/format "<text x=\"%g\" y=\"%d\" text-anchor=\"middle\" font-style=\"italic\">%s</text>\n" (+ left (/ plot-w 2)) (+ top plot-h 40) (esc (header 0)))
    (string/format "<text transform=\"translate(16 %g) rotate(-90)\" text-anchor=\"middle\" font-style=\"italic\">%s</text>\n" (+ top (/ plot-h 2)) (esc (header 1))))
  (buffer/push out "</svg>\n")
  (string out))

(defn- nice-floor [x] (/ (math/floor (* 10 x)) 10))
(defn- nice-ceil [x] (/ (math/ceil (* 10 x)) 10))

(defn- svg-tree
  "Rows node,left,right,height: a dendrogram drawn sideways, leaves on the
  left. A row with empty left and right gives a leaf's own mark, drawn as an
  open circle on its line. The axis runs from the nearest tenth below the
  smallest value; the header's last column names it."
  [{:header header :rows rows}]
  (def kids @{})
  (def height @{})
  (def mark @{})
  (each [node l r h] rows
    (if (empty? l)
      (put mark node (scan-number h))
      (do (put kids node [l r]) (put height node (scan-number h)))))
  (def children (tabseq [[_ [l r]] :pairs kids x :in [l r]] x true))
  (def root (find |(not (children $)) (keys kids)))
  (def leaves @[])
  (defn walk [x] (if-let [[l r] (kids x)] (do (walk l) (walk r)) (array/push leaves x)))
  (walk root)
  (def lo (nice-floor (min ;(values height) ;(values mark))))
  (def hi (nice-ceil (max ;(values height))))
  (def row-h 18)
  (def label-w 120)
  (def plot-w 460)
  (def top 10)
  (def width (+ label-w plot-w 30))
  (def height-px (+ top (* row-h (length leaves)) 50))
  (defn px [h] (+ label-w (* plot-w (/ (- h lo) (- hi lo)))))
  (def ys @{})
  (eachp [i l] leaves (put ys l (+ top (* i row-h) (/ row-h 2))))
  (def out @"")
  (buffer/push out (svg-open width height-px))
  (defn y-of [x] (or (ys x) (let [[l r] (kids x) y (/ (+ (y-of l) (y-of r)) 2)] (put ys x y) y)))
  (defn x-of [x] (if (kids x) (px (height x)) label-w))
  (eachp [node [l r]] kids
    (def x (px (height node)))
    (each c [l r]
      (buffer/push out (string/format "<line x1=\"%g\" y1=\"%g\" x2=\"%g\" y2=\"%g\" stroke=\"#000\"/>\n" (x-of c) (y-of c) x (y-of c))))
    (buffer/push out (string/format "<line x1=\"%g\" y1=\"%g\" x2=\"%g\" y2=\"%g\" stroke=\"#000\"/>\n" x (y-of l) x (y-of r))))
  (each l leaves
    (buffer/push out (string/format "<text x=\"%d\" y=\"%g\" text-anchor=\"end\" font-size=\"13\">%s</text>\n" (- label-w 8) (+ (ys l) 4) (esc l)))
    (when-let [m (mark l)]
      (buffer/push out (string/format "<circle cx=\"%g\" cy=\"%g\" r=\"3.5\" fill=\"#fff\" stroke=\"#000\" stroke-width=\"1.5\"/>\n" (px m) (ys l)))))
  (def axis-y (+ top (* row-h (length leaves)) 6))
  (buffer/push out (string/format "<line x1=\"%d\" y1=\"%g\" x2=\"%g\" y2=\"%g\" stroke=\"#000\"/>\n" label-w axis-y (px hi) axis-y))
  (loop [t :range-to [0 (math/round (* 10 (- hi lo)))]]
    (def v (+ lo (/ t 10)))
    (buffer/push out
      (string/format "<line x1=\"%g\" y1=\"%g\" x2=\"%g\" y2=\"%g\" stroke=\"#000\"/>\n" (px v) axis-y (px v) (+ axis-y 5))
      (string/format "<text x=\"%g\" y=\"%g\" text-anchor=\"middle\" font-size=\"12\">%.1f</text>\n" (px v) (+ axis-y 18) v)))
  (buffer/push out (string/format "<text x=\"%g\" y=\"%g\" text-anchor=\"middle\" font-style=\"italic\">%s</text>\n"
                                  (+ label-w (/ plot-w 2)) (+ axis-y 38) (esc (last header))))
  (buffer/push out "</svg>\n")
  (string out))

(defn- marker [kind x y]
  (case kind
    "filled" (string/format "<circle cx=\"%g\" cy=\"%g\" r=\"4\" fill=\"#000\"/>\n" x y)
    "square" (string/format "<rect x=\"%g\" y=\"%g\" width=\"9\" height=\"9\" fill=\"#fff\" stroke=\"#000\" stroke-width=\"1.5\"/>\n" (- x 4.5) (- y 4.5))
    "open" (string/format "<circle cx=\"%g\" cy=\"%g\" r=\"4\" fill=\"#fff\" stroke=\"#000\" stroke-width=\"1.5\"/>\n" x y)
    (string/format "<circle cx=\"%g\" cy=\"%g\" r=\"3\" fill=\"#aaa\"/>\n" x y)))

(defn- svg-lines
  "Rows x,series,y: one line per series over the x values in order, evenly
  spaced, with a different marker and dash for each series and a legend.
  The y axis runs from the nearest ten below the smallest value to 100. The
  header names the axes."
  [{:header header :rows rows}]
  (def xs (distinct-in-order (map first rows)))
  (def series (distinct-in-order (map |($ 1) rows)))
  (def value (tabseq [[x s y] :in rows] [x s] (scan-number y)))
  (def lo (* 10 (math/floor (/ (min ;(values value)) 10))))
  (def hi 100)
  (def left 50)
  (def plot-w 440)
  (def plot-h 220)
  (def top (+ 12 (* 20 (length series))))
  (def width (+ left plot-w 30))
  (def height (+ top plot-h 50))
  (defn px [i] (+ left 20 (* (- plot-w 40) (/ i (max 1 (- (length xs) 1))))))
  (defn py [y] (+ top (* plot-h (/ (- hi y) (- hi lo)))))
  (def markers ["filled" "open" "square"])
  (def dashes ["" "6 3" "2 3"])
  (def out @"")
  (buffer/push out (svg-open width height))
  (eachp [k s] series
    (def y (+ 10 (* 20 k)))
    (buffer/push out
      (string/format "<line x1=\"0\" y1=\"%d\" x2=\"30\" y2=\"%d\" stroke=\"#000\" stroke-width=\"1.5\" stroke-dasharray=\"%s\"/>\n" y y (dashes (% k 3)))
      (marker (markers (% k 3)) 15 y)
      (string/format "<text x=\"38\" y=\"%d\" font-size=\"13\">%s</text>\n" (+ y 4) (esc s))))
  (loop [t :range-to [lo hi 10]]
    (buffer/push out
      (string/format "<line x1=\"%d\" y1=\"%g\" x2=\"%d\" y2=\"%g\" stroke=\"#ddd\"/>\n" left (py t) (+ left plot-w) (py t))
      (string/format "<text x=\"%d\" y=\"%g\" text-anchor=\"end\" font-size=\"12\">%d</text>\n" (- left 6) (+ (py t) 4) t)))
  (buffer/push out
    (string/format "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"#000\"/>\n" left top left (+ top plot-h))
    (string/format "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"#000\"/>\n" left (+ top plot-h) (+ left plot-w) (+ top plot-h)))
  (eachp [i x] xs
    (buffer/push out (string/format "<text x=\"%g\" y=\"%d\" text-anchor=\"middle\" font-size=\"12\">%s</text>\n" (px i) (+ top plot-h 18) (esc x))))
  (eachp [k s] series
    (def pts (seq [[i x] :pairs xs :let [v (value [x s])] :when v] (string/format "%g,%g" (px i) (py v))))
    (buffer/push out (string/format "<polyline points=\"%s\" fill=\"none\" stroke=\"#000\" stroke-width=\"1.5\" stroke-dasharray=\"%s\"/>\n" (string/join pts " ") (dashes (% k 3))))
    (eachp [i x] xs
      (when-let [v (value [x s])] (buffer/push out (marker (markers (% k 3)) (px i) (py v))))))
  (buffer/push out
    (string/format "<text x=\"%g\" y=\"%d\" text-anchor=\"middle\" font-style=\"italic\">%s</text>\n" (+ left (/ plot-w 2)) (+ top plot-h 40) (esc (header 0)))
    (string/format "<text transform=\"translate(14 %g) rotate(-90)\" text-anchor=\"middle\" font-style=\"italic\">%s</text>\n" (+ top (/ plot-h 2)) (esc (header 2))))
  (buffer/push out "</svg>\n")
  (string out))

(defn- svg-dots
  "Rows label,x,kind: one row per label, in order of first appearance, with
  a dot at each x. Kind is open (a grey ring), filled (a black dot) or median
  (a vertical bar). The axis runs from 0 to the next ten above the largest x,
  with lines every 10 and numbers every 20, or, up to 20, lines every 1 and
  numbers every 2. Where every x is 1000 or more (years), the axis starts at
  the ten below the smallest. The header names the axis (its second field)."
  [{:header header :rows rows}]
  (def labels (distinct-in-order (map first rows)))
  (def xs (map |(scan-number ($ 1)) rows))
  (def x-min (if (>= (min ;xs) 1000) (* 10 (math/floor (/ (min ;xs) 10))) 0))
  (def x-max (* 10 (math/ceil (/ (max ;xs) 10))))
  (def [grid-step label-step] (if (<= (- x-max x-min) 20) [1 2] [10 20]))
  (def row-h 18)
  (def label-w (max 150 (+ 12 (* 7 (max 0 ;(map |(length ($ 0)) rows))))))
  (def plot-w 420)
  (def top 10)
  (def axis-y (+ top (* row-h (length labels)) 6))
  (def width (+ label-w plot-w 20))
  (def height (+ axis-y 50))
  (defn px [x] (+ label-w (* plot-w (/ (- x x-min) (- x-max x-min)))))
  (defn ry [l] (+ top (* row-h (index-of l labels)) (/ row-h 2)))
  (def out @"")
  (buffer/push out (svg-open width height))
  (loop [t :range-to [x-min x-max grid-step]]
    (buffer/push out (string/format "<line x1=\"%g\" y1=\"%d\" x2=\"%g\" y2=\"%d\" stroke=\"#e4e4e4\"/>\n" (px t) top (px t) axis-y)))
  (each l labels
    (buffer/push out (string/format "<text x=\"%d\" y=\"%g\" text-anchor=\"end\" font-size=\"13\">%s</text>\n" (- label-w 8) (+ (ry l) 4) (esc l))))
  (each kind ["open" "filled" "median"]
    (each [l x k] rows
      (when (= k kind)
        (def cx (px (scan-number x)))
        (def cy (ry l))
        (buffer/push out
          (case k
            "median" (string/format "<line x1=\"%g\" y1=\"%g\" x2=\"%g\" y2=\"%g\" stroke=\"#000\" stroke-width=\"2.5\"/>\n" cx (- cy 7) cx (+ cy 7))
            "filled" (string/format "<circle cx=\"%g\" cy=\"%g\" r=\"3.5\" fill=\"#000\" fill-opacity=\"0.75\"/>\n" cx cy)
            (string/format "<circle cx=\"%g\" cy=\"%g\" r=\"3.5\" fill=\"none\" stroke=\"#777\" stroke-width=\"1.2\"/>\n" cx cy))))))
  (buffer/push out (string/format "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"#000\"/>\n" label-w axis-y (+ label-w plot-w) axis-y))
  (loop [t :range-to [x-min x-max label-step]]
    (buffer/push out
      (string/format "<line x1=\"%g\" y1=\"%d\" x2=\"%g\" y2=\"%d\" stroke=\"#000\"/>\n" (px t) axis-y (px t) (+ axis-y 5))
      (string/format "<text x=\"%g\" y=\"%d\" text-anchor=\"middle\" font-size=\"12\">%d</text>\n" (px t) (+ axis-y 18) t)))
  (buffer/push out
    (string/format "<text x=\"%g\" y=\"%d\" text-anchor=\"middle\" font-style=\"italic\">%s</text>\n" (+ label-w (/ plot-w 2)) (+ axis-y 40) (esc (header 1))))
  (buffer/push out "</svg>\n")
  (string out))

(defn figure-svg
  "The SVG of a figure loaded by load-studies."
  [fig]
  (case (fig :kind)
    "svg" (fig :svg)
    "grid" (svg-grid fig)
    "strips" (svg-strips fig)
    "histogram" (svg-histogram fig)
    "tree" (svg-tree fig)
    "lines" (svg-lines fig)
    "dots" (svg-dots fig)
    "bars" (svg (seq [[l v] :in (fig :rows)] [l (scan-number v)]))))
