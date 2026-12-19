# Combine sample.tsv and the analyst's codes.tsv; print H, the share of
# non-official texts that appeared under an invented name or an allonym, with
# its Wilson interval, the share of each code overall and by genre, and the
# texts coded invented, allonym, misattributed or dead name. Writes chart.csv.
#
#   janet research/pseudonyms/summarise.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/pseudonyms")
(def codes-in-order ["named" "initials" "none" "invented" "allonym" "misattributed" "dead name"])
(def labels {"named" "Own name" "initials" "Initials only" "none" "No name"
             "invented" "Invented name" "allonym" "Another's name (allonym)"
             "misattributed" "Another's name (misattributed)" "dead name" "A dead person's name"})
(def genres ["literary" "controversy" "other"])
(def listed ["invented" "allonym" "misattributed" "dead name"])

(defn share [rows code]
  (def k (count |(= code ($ :code)) rows))
  (string/format "%3d  %6s" k (ev/pct (/ k (max 1 (length rows))))))

(defn main [& _]
  (def sample (ev/read-tsv (string dir "/sample.tsv")))
  (def codes (tabseq [c :in (ev/read-tsv (string dir "/codes.tsv"))] (c :id) c))
  (each s sample
    (def c (or (codes (s :id)) (errorf "%s: in the sample but not coded" (s :id))))
    (unless (or (= "official" (c :code)) (index-of (c :code) codes-in-order))
      (errorf "%s: bad code %s" (s :id) (c :code)))
    (unless (index-of (c :genre) genres) (errorf "%s: bad genre %s" (s :id) (c :genre))))
  (unless (= (length codes) (length sample)) (error "codes.tsv has texts not in the sample"))

  (def rows (seq [s :in sample] (merge s (codes (s :id)))))
  (def coded (filter |(not= "official" ($ :code)) rows))
  (def no-tp (count |(= "no" ($ :has-title-page)) coded))
  (print (string/format "%d texts in the sample; %d official, left out; %d coded (%d without a title page)."
                        (length rows) (- (length rows) (length coded)) (length coded) no-tp))

  (def h (count |(index-of ($ :code) ["invented" "allonym"]) coded))
  (def n (length coded))
  (def [lo hi] (ev/wilson h n))
  (print (string/format "\nH = %d/%d = %s (95%% interval %s to %s)" h n (ev/pct (/ h n)) (ev/pct lo) (ev/pct hi)))
  (def concealed (count |(index-of ($ :code) ["initials" "none"]) coded))
  (print (string/format "Initials or no name: %d/%d = %s" concealed n (ev/pct (/ concealed n))))

  (print "\nBy code       all         " (string/join (map |(string/format "%-12s" $) genres)))
  (each code codes-in-order
    (prin (string/format "%-13s %s" code (share coded code)))
    (each g genres
      (prin "  " (share (filter |(= g ($ :genre)) coded) code)))
    (print))
  (prin (string/format "%-13s %3d        " "total" n))
  (each g genres (prin (string/format "  %3d         " (count |(= g ($ :genre)) coded))))
  (print)

  (print "\nTexts under an invented name, an allonym, a misattribution or a dead name:")
  (each r rows
    (when (index-of (r :code) listed)
      (print (string/format "  %s %s [%s, %s] %s" (r :year) (r :id) (r :code) (r :genre) (r :note)))))

  (spit (string dir "/chart.csv")
        (string "label,books\n"
                (string/join (seq [code :in codes-in-order]
                               (string (labels code) "," (count |(= code ($ :code)) coded)))
                             "\n")
                "\n"))
  (print "wrote " dir "/chart.csv"))
