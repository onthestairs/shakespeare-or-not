# Combine matches.tsv with the analyst's checks.tsv; print, for each name and
# group, the share of kept occurrences printed with a hyphen, with 95% Wilson
# intervals, and write chart.csv.
#
#   janet research/hyphenation/summarise.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/hyphenation")
(def groups [["shakespeare" "Shakespeare"] ["real" "Real surnames"] ["pseudonym" "Pseudonyms"]])

(defn pct [x] (string/format "%.1f%%" (* 100 x)))

(defn main [& _]
  (def matches (ev/read-tsv (string dir "/matches.tsv")))
  (def checks (tabseq [r :in (ev/read-tsv (string dir "/checks.tsv"))] (r :id) r))
  # name -> {:group :total :checked :kept {join count} :texts {id hyphenated?}}
  (def names @{})
  (def order @[])
  (each m matches
    (def name (m :name))
    (unless (names name)
      (array/push order name)
      (put names name @{:group (m :group) :total 0 :checked 0 :kept @{} :texts @{}}))
    (def s (names name))
    (put s :total (+ 1 (s :total)))
    (when-let [c (checks (m :id))]
      (put s :checked (+ 1 (s :checked)))
      (when (= "yes" (c :kept))
        (def j (m :join))
        (put (s :kept) j (+ 1 (get (s :kept) j 0)))
        (when (or (= j "hyphen") (= j "solid"))
          (def t (first (string/split "-" (m :id))))
          (put (s :texts) t (or (get (s :texts) t) (= j "hyphen")))))))
  (defn stats [s]
    (def h (get (s :kept) "hyphen" 0))
    (def n (+ h (get (s :kept) "solid" 0)))
    # Weight for pooling: estimated kept solid-or-hyphen occurrences in all matches.
    (def w (* n (/ (s :total) (max 1 (s :checked)))))
    {:h h :n n :w w :share (/ h (max n 1))
     :texts (length (s :texts)) :htexts (count identity (values (s :texts)))})
  (print (string/format "%-12s %6s %6s %6s %6s %6s %6s  %s" "name" "total" "check" "kept" "break" "space" "hyph/n" "share (95% CI); texts with a hyphen"))
  (def chart @[])
  (each [g label] groups
    (var gh 0) (var gw 0) (var gn 0) (var gt 0) (var ght 0)
    (def rows @[])
    (each name (filter |(= g ((names $) :group)) order)
      (def s (names name))
      (def st (stats s))
      (def [lo hi] (ev/wilson (st :h) (st :n)))
      (print (string/format "%-12s %6d %6d %6d %6d %6d %3d/%-3d %s (%s–%s); %d/%d texts"
                            name (s :total) (s :checked) (sum (values (s :kept)))
                            (get (s :kept) "break" 0) (get (s :kept) "space" 0)
                            (st :h) (st :n) (pct (st :share)) (pct lo) (pct hi) (st :htexts) (st :texts)))
      (+= gh (* (st :share) (st :w)))
      (+= gw (st :w))
      (+= gn (st :n))
      (+= gt (st :texts))
      (+= ght (st :htexts))
      (when (not= g "shakespeare")
        (array/push rows [(string "  " name " (n=" (st :n) ")") (/ (math/round (* 1000 (st :share))) 10)])))
    (def share (/ gh (max gw 1)))
    (def [lo hi] (ev/wilson (math/round gh) (math/round gw)))
    (print (string/format "=> %s: H = %s (95%% CI %s–%s), %d occurrences; %d/%d texts use a hyphen\n"
                          label (pct share) (pct lo) (pct hi) gn ght gt))
    (array/push chart [(string label " (n=" gn ")") (/ (math/round (* 1000 share)) 10)])
    (array/concat chart rows))
  (spit (string dir "/chart.csv")
        (string "label,percent hyphenated\n"
                (string/join (seq [[l v] :in chart] (string l "," v)) "\n") "\n"))
  (print "wrote " dir "/chart.csv"))
