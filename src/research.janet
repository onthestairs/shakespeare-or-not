# Our own studies: research/<id>/STUDY.txt (a record like an argument file:
# header, then == Question ==, == Prediction ==, == Method ==, == Result ==)
# and an optional research/<id>/chart.csv of "label,value" rows. Figures for
# the study page are in research/<id>/figures/: <name>.svg, drawn by hand, or
# <name>.<kind>.csv, drawn by figure-svg below, where kind is grid, strips or
# histogram. STUDY.txt places each with a line "figure: <name> | <caption>".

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

(def figure-kinds ["grid" "strips" "histogram"])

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
  (def label-w 230)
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
  be empty). The header names the axes."
  [{:header header :rows rows}]
  (def bins (seq [[x c l] :in rows :when (empty? l)] [(scan-number x) (scan-number c)]))
  (def marks (seq [[x c l] :in rows :unless (empty? l)] [(scan-number x) l]))
  (def xs (sorted (map first bins)))
  (def bin-w (if (> (length xs) 1) (min ;(seq [i :range [1 (length xs)]] (- (xs i) (xs (- i 1))))) 1))
  (def x-max (* 10 (math/ceil (/ (max ;(map |(+ (first $) bin-w) bins) ;(map first marks)) 10))))
  (def c-max (max 1 ;(map last bins)))
  (def left 60)
  (def plot-w 480)
  (def plot-h 200)
  (def top 40)
  (def width (+ left plot-w 20))
  (def height (+ top plot-h 50))
  (defn px [x] (+ left (* plot-w (/ x x-max))))
  (defn py [c] (+ top (- plot-h (* plot-h (/ c c-max)))))
  (def out @"")
  (buffer/push out (svg-open width height))
  (each [x c] bins
    (buffer/push out (string/format "<rect x=\"%g\" y=\"%g\" width=\"%g\" height=\"%g\" fill=\"#000\"/>\n"
                                    (px x) (py c) (- (px (+ x bin-w)) (px x)) (- (+ top plot-h) (py c)))))
  (buffer/push out
    (string/format "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"#000\"/>\n" left (+ top plot-h) (+ left plot-w) (+ top plot-h))
    (string/format "<line x1=\"%d\" y1=\"%d\" x2=\"%d\" y2=\"%d\" stroke=\"#000\"/>\n" left top left (+ top plot-h)))
  (loop [t :range-to [0 x-max 10]]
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

(defn figure-svg
  "The SVG of a figure loaded by load-studies."
  [fig]
  (case (fig :kind)
    "svg" (fig :svg)
    "grid" (svg-grid fig)
    "strips" (svg-strips fig)
    "histogram" (svg-histogram fig)))
