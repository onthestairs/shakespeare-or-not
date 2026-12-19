# Combine matches.tsv with the analyst's classifications.tsv; print counts,
# proportions and 95% Wilson intervals, and write chart.csv.
#
#   janet research/ever-living/summarise.janet   (from the project root)

(def dir "research/ever-living")
(def classes ["divine" "dead person" "living person" "abstract" "unclear"])
(def excluded ["adverbial" "not english" "false match"])

(defn read-tsv [path]
  (def lines (filter |(not (empty? $)) (string/split "\n" (slurp path))))
  (def cols (map keyword (string/split "\t" (first lines))))
  (seq [l :in (array/slice lines 1)]
    (table ;(mapcat (fn [c v] [c v]) cols (string/split "\t" l)))))

(defn wilson [k n]
  (if (= n 0) [0 0]
    (let [z 1.96 p (/ k n)
          d (+ 1 (/ (* z z) n))
          c (/ (+ p (/ (* z z) (* 2 n))) d)
          h (/ (* z (math/sqrt (+ (/ (* p (- 1 p)) n) (/ (* z z) (* 4 n n))))) d)]
      [(- c h) (+ c h)])))

(defn pct [x] (string/format "%.1f%%" (* 100 x)))

(defn main [& _]
  (def matches (read-tsv (string dir "/matches.tsv")))
  (def cls (tabseq [r :in (read-tsv (string dir "/classifications.tsv"))] (r :id) r))
  (def counts @{})
  (def texts @{})
  (var unclassified 0)
  (each m matches
    (if-let [c (cls (m :id))]
      (do
        (def k (c :class))
        (unless (or (index-of k classes) (index-of k excluded))
          (errorf "%s: unknown class %q" (m :id) k))
        (put counts k (+ 1 (get counts k 0)))
        (unless (index-of k excluded)
          (put texts (first (string/split "-" (m :id))) true)))
      (++ unclassified)))
  (def n (sum (map |(get counts $ 0) classes)))
  (print (length matches) " matches; " unclassified " unclassified")
  (each k excluded (print "excluded (" k "): " (get counts k 0)))
  (print n " occurrences in " (length texts) " distinct texts\n")
  (each k classes
    (def c (get counts k 0))
    (def [lo hi] (wilson c n))
    (print (string/format "%-14s %4d  %6s  (95%% CI %s–%s)" k c (pct (/ c (max n 1))) (pct lo) (pct hi))))
  (def human (+ (get counts "dead person" 0) (get counts "living person" 0)))
  (print "\nhuman referents: " human "; living share "
         (pct (/ (get counts "living person" 0) (max human 1))))
  (def poets (filter |(and (cls ($ :id)) (= "yes" (get (cls ($ :id)) :poet))) matches))
  (print "applied to a poet or writer: " (length poets))
  (each p poets (print "  " (p :id) " " (p :year) " " (get (cls (p :id)) :class) ": " (get (cls (p :id)) :note)))
  (spit (string dir "/chart.csv")
        (string "class,count\n"
                (string/join (seq [k :in classes] (string k "," (get counts k 0))) "\n") "\n"))
  (print "\nwrote " dir "/chart.csv"))
