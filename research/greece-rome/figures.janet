# Write the data for the study page's figures. Added after the result was
# reported; the breakdowns by decade and by book were not registered.
#
# Writes, in figures/:
#   funnel.bars.csv   from all the matches to the passages of praise
#   decades.bars.csv  the matches in each decade, with the passages of
#                     praise among them
#   books.bars.csv    the ten books with the most matches
#
#   janet research/greece-rome/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/greece-rome")

# Short titles for the books with the most matches, by text.
(def short-titles
  {"A02299" "Guevara: The Dial of Princes"
   "A10357" "Raleigh: The History of the World"
   "A06128" "Livy: The Roman History"
   "A06134" "Lloyd: The Consent of Time"
   "A06143" "Lloyd: The Stratagems of Jerusalem"
   "A21218" "Eliot: Ortho-epia Gallica"
   "A03058" "Herbert: The Temple"
   "A16275" "Bodin: The Six Books of a Commonweal"
   "A11395" "Du Bartas: Divine Weeks and Works"
   "A14290" "Vaughan: The Church Militant"})

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

(defn main [& _]
  (def codes (tabseq [r :in (ev/read-tsv (string dir "/codes.tsv"))] (r :id) r))
  (def matches (ev/read-tsv (string dir "/matches.tsv")))
  (defn praise? [m] (= "praise" (get-in codes [(m :id) :code])))
  (defn borderline? [m] (string/has-prefix? "borderline" (get-in codes [(m :id) :note])))
  (os/mkdir (string dir "/figures"))

  # The funnel.
  (def praise (filter praise? matches))
  (def others (filter |(not= "Ben Jonson" (get-in codes [($ :id) :praiser])) praise))
  (def writers (mapcat |(string/split "; " (get-in codes [($ :id) :praised])) others))
  (spit-csv "funnel.bars.csv" "label,count"
            [["Matches read" (length matches)]
             ["Praise or borderline" (count |(or (praise? $) (borderline? $)) matches)]
             ["Praise of a modern writer" (length praise)]
             ["The same by others than Jonson" (length others)]
             ["Writers so praised (W)" (length writers)]])

  # By decade.
  (def decades @{})
  (each m matches
    # 1650, the last year searched, goes with the 1640s, as in chart.csv.
    (def d (min 1640 (* 10 (math/floor (/ (scan-number (m :year)) 10)))))
    (def [n p] (get decades d [0 0]))
    (put decades d [(+ n 1) (+ p (if (praise? m) 1 0))]))
  (spit-csv "decades.bars.csv" "label,matches"
            (seq [d :in (sorted (keys decades)) :let [[n p] (decades d)]]
              [(string/format "%s (%d praise)" (if (= d 1640) "1640–50" (string d "s")) p) n]))

  # By book.
  (def books @{})
  (each m matches (put books (m :text) (+ 1 (get books (m :text) 0))))
  (def top (array/slice (sort-by |[(- (books $)) $] (keys books)) 0 10))
  (spit-csv "books.bars.csv" "label,matches"
            (seq [t :in top]
              [(or (short-titles t) (errorf "no short title for %s" t)) (books t)]))
  (print "wrote " dir "/figures"))
