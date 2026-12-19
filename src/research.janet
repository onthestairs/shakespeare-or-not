# Our own studies: research/<id>/STUDY.txt (a record like an argument file:
# header, then == Question ==, == Prediction ==, == Method ==, == Result ==)
# and an optional research/<id>/chart.csv of "label,value" rows.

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

(defn load-studies
  "Table of study id -> {:id :header :sections :chart}."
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
              :chart (when (os/stat csv) (parse-csv (slurp csv)))}))))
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
