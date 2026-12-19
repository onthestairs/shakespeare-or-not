# Combine matches.tsv, sample-order.txt and the analyst's codes.tsv; print W,
# the number of distinct modern writers other than Bacon and Shakespeare
# praised by comparison with Greece and Rome in texts not by Jonson, with the
# passages, then Jonson's own uses and the "insolent Greece" matches.
# Writes chart.csv.
#
#   janet research/greece-rome/summarise.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/greece-rome")
(def to-read 1200)
(def excluded-writers ["Francis Bacon" "William Shakespeare"])
(def decades (range 1590 1650 10)) # the last runs to 1650, the end of the range

(defn main [& _]
  (def matches (tabseq [m :in (ev/read-tsv (string dir "/matches.tsv"))] (m :id) m))
  (def codes (tabseq [c :in (ev/read-tsv (string dir "/codes.tsv"))] (c :id) c))
  (def order (filter |(not (empty? $)) (string/split "\n" (slurp (string dir "/sample-order.txt")))))
  (def read (array/slice order 0 (min to-read (length order))))
  (each id read
    (def c (or (codes id) (errorf "%s: in the sample but not coded" id)))
    (unless (index-of (c :code) ["praise" "other"]) (errorf "%s: bad code %s" id (c :code))))
  (print (string/format "%d matches not by Jonson; %d read." (length order) (length read)))

  (def praise (seq [id :in read :when (= "praise" ((codes id) :code))] (merge (matches id) (codes id))))
  (def counted @{})
  (print "\nPraise of a modern writer by comparison with Greece and Rome:")
  (each p (sort-by |(scan-number ($ :year)) praise)
    (def writers (string/split "; " (p :praised)))
    (def jonson? (= "Ben Jonson" (p :praiser)))
    (each w writers
      (unless (or jonson? (index-of w excluded-writers))
        (unless (counted w) (put counted w (scan-number (p :year))))))
    (print (string/format "  %s %s: %s, by %s%s" (p :year) (p :id) (p :praised) (p :praiser)
                          (if (or jonson? (all |(index-of $ excluded-writers) writers)) " (not counted)" ""))))
  (def W (length counted))
  (print (string/format "\nW = %d distinct writers: %s" W (string/join (sorted (keys counted)) ", ")))

  (def jonson (filter |(= "yes" ($ :jonson)) (values matches)))
  (print (string/format "\nMatches in texts by Jonson: %d" (length jonson)))
  (def ins (ev/read-tsv (string dir "/insolent.tsv")))
  (print (string/format "\"Insolent\" near Greece, texts dated 1640 or earlier: %d" (length ins)))
  (each m ins (print (string/format "  %s %s %s: %s" (m :year) (m :text) (m :author) (m :match))))

  (spit (string dir "/chart.csv")
        (string "label,writers\n"
                (string/join (seq [d :in decades]
                               (def end (if (= d (last decades)) (+ d 10) (+ d 9)))
                               (string (if (= d (last decades)) (string d "–50") (string d "s")) ","
                                       (count |(<= d $ end) (values counted))))
                             "\n")
                "\n"))
  (print "wrote " dir "/chart.csv"))
