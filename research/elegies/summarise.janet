# Combine roster.tsv, candidates.tsv and the analyst's decisions.tsv; print,
# for each writer, the earliest commemoration and notice found, and for each
# group the share commemorated within two and seven years and the share with
# any notice, with 95% Wilson intervals. Writes chart.csv.
#
#   janet research/elegies/summarise.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/elegies")
(def decisions ["commemoration" "notice" "other" "screened out" "not reviewed"])

(defn- slug [writer]
  (last (string/split " " (first (string/split "," writer)))))

(defn- findings
  "Map each slug to {:commemoration year :notice year}, the earliest of each.
  A commemoration also counts as a notice."
  [candidates-file decisions-file]
  (def years (tabseq [c :in (ev/read-tsv candidates-file)] (c :id) (scan-number (c :year))))
  (def decided (ev/read-tsv decisions-file))
  (def out @{})
  (each d decided
    (def k (d :decision))
    (unless (index-of k decisions) (errorf "%s: unknown decision %q" (d :id) k))
    (def y (or (years (d :id)) (errorf "%s: not a candidate" (d :id))))
    (def s (get-in (string/split "-" (d :id)) [1]))
    (unless (out s) (put out s @{}))
    (def f (out s))
    (defn earliest [key] (put f key (min y (get f key y))))
    (when (= k "commemoration") (earliest :commemoration) (earliest :notice))
    (when (= k "notice") (earliest :notice)))
  (def ids (tabseq [d :in decided] (d :id) true))
  (when-let [missing (find |(not (ids $)) (keys years))]
    (errorf "%s has no decision" missing))
  out)

(defn- within [f key died years]
  (when-let [y (get f key)] (<= (- y died) years)))

(defn main [& _]
  (def roster (ev/read-tsv (string dir "/roster.tsv")))
  (def found (findings (string dir "/candidates.tsv") (string dir "/decisions.tsv")))
  (def rows
    (seq [r :in roster]
      (def died (scan-number (r :died)))
      (def f (get found (slug (r :writer)) @{}))
      (merge r {:died died
                :two (within f :commemoration died 2)
                :seven (within f :commemoration died 7)
                :notice (within f :notice died 7)
                :first (get f :commemoration)})))
  (print (string/format "%-44s %5s %4s %4s  %-6s %3s %3s %3s" "writer" "died" "prof" "rank" "commem" "≤2" "≤7" "any"))
  (each r rows
    (print (string/format "%-44s %5d %4s %4s  %-6s %3s %3s %3s"
                          (r :writer) (r :died) (r :professional) (r :rank)
                          (if (r :first) (string (r :first)) "-")
                          (if (r :two) "yes" "") (if (r :seven) "yes" "") (if (r :notice) "yes" ""))))
  (def others (filter |(not= "William Shakespeare" ($ :writer)) rows))
  (def groups
    [["Professional playwrights" (filter |(= "yes" ($ :professional)) others)]
     ["All writers" others]
     ["Knights, peers and sovereign" (filter |(= "yes" ($ :rank)) others)]
     ["Other writers" (filter |(= "no" ($ :rank)) others)]])
  (print "\nApart from Shakespeare:")
  (def chart @[])
  (each [label g] groups
    (def n (length g))
    (defn share [key]
      (def k (count |($ key) g))
      (def [lo hi] (ev/wilson k n))
      [k (string/format "%d/%d = %s (95%% CI %s–%s)" k n (ev/pct (/ k (max n 1))) (ev/pct lo) (ev/pct hi))])
    (def [k2 s2] (share :two))
    (print (string/format "%s:\n  within 2 years %s\n  within 7 years %s\n  any notice     %s"
                          label s2 ((share :seven) 1) ((share :notice) 1)))
    (array/push chart [(string label " (n=" n ")") (/ (math/round (* 1000 (/ k2 (max n 1)))) 10)]))
  (def b (get (findings (string dir "/beaumont-candidates.tsv") (string dir "/beaumont-decisions.tsv")) "Beaumont" @{}))
  (print (string/format "\nBeaumont (d. 1616, not counted): commemoration %s, earliest notice %s"
                        (string (get b :commemoration "none")) (string (get b :notice "none"))))
  (spit (string dir "/chart.csv")
        (string "label,percent commemorated within two years\n"
                (string/join (seq [[l v] :in chart] (string l "," v)) "\n") "\n"))
  (print "wrote " dir "/chart.csv"))
