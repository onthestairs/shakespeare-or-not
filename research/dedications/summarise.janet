# Combine candidates.tsv, sample-order.txt and the analyst's codes.tsv; print
# the share of sampled dedications professing love (L), total devotion (T),
# or either (I), with 95% Wilson intervals, then the Southampton dedications.
# Writes chart.csv.
#
#   janet research/dedications/summarise.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/dedications")
(def target 150)

(defn- yes? [s] (= s "yes"))

(defn- check [c]
  (unless (or (= (c :eligible) "no")
              (and (= (c :eligible) "yes") (index-of (c :love) ["yes" "no"]) (index-of (c :devotion) ["yes" "no"])))
    (errorf "%s: bad codes" (c :id))))

(defn- share [label k n]
  (def [lo hi] (ev/wilson k n))
  (print (string/format "  %-28s %3d/%d = %s (95%% CI %s–%s)" label k n (ev/pct (/ k n)) (ev/pct lo) (ev/pct hi))))

(defn main [& _]
  (def cands (tabseq [c :in (ev/read-tsv (string dir "/candidates.tsv"))] (c :id) c))
  (def codes (tabseq [c :in (ev/read-tsv (string dir "/codes.tsv"))] (c :id) c))
  (eachp [id c] codes
    (unless (cands id) (errorf "%s: not a candidate" id))
    (check c))
  (def order (filter |(not (empty? $)) (string/split "\n" (slurp (string dir "/sample-order.txt")))))
  (defn southampton? [id] (yes? ((cands id) :southampton)))

  # Walk the seeded order until the target number of eligible dedications,
  # not to Southampton, have been coded. Every candidate passed must be coded.
  (def sample @[])
  (var read 0)
  (each id order
    (when (= (length sample) target) (break))
    (def c (or (codes id) (errorf "%s: reached in the sample order but not coded" id)))
    (++ read)
    (when (and (yes? (c :eligible)) (not (southampton? id)))
      (array/push sample c)))
  (def n (length sample))
  (def not-eligible (filter |(and (not (yes? ($ :eligible))) (not (southampton? ($ :id))))
                            (map codes (array/slice order 0 read))))
  (print (string/format "Read %d of %d candidates in seeded order; %d eligible (not to Southampton), %d not eligible, %d to Southampton."
                        read (length order) n (length not-eligible)
                        (count southampton? (array/slice order 0 read))))
  (def reasons @{})
  (each c not-eligible
    (def r (first (string/split ":" (c :reason))))
    (put reasons r (+ 1 (get reasons r 0))))
  (each [r k] (sort-by |(- ($ 1)) (pairs reasons))
    (print (string/format "  not eligible, %s: %d" r k)))
  (def L (count |(yes? ($ :love)) sample))
  (def T (count |(yes? ($ :devotion)) sample))
  (def I (count |(or (yes? ($ :love)) (yes? ($ :devotion))) sample))
  (def B (count |(and (yes? ($ :love)) (yes? ($ :devotion))) sample))
  (print "\nDedications to peers, 1585–1605:")
  (share "love or total devotion (I)" I n)
  (share "love (L)" L n)
  (share "total devotion (T)" T n)
  (share "both" B n)

  (print "\nTo Southampton, 1585–1615:")
  (def south (sort-by |($ :year) (filter |(yes? ($ :southampton)) (values cands))))
  (each s south
    (def c (or (codes (s :id)) (errorf "%s: Southampton candidate not coded" (s :id))))
    (print (string/format "  %s %s  %-3s L %-3s T %-3s  %s"
                          (s :year) (s :id) (c :eligible) (or (c :love) "") (or (c :devotion) "")
                          (string/slice (s :title) 0 (min 50 (length (s :title)))))))
  (def others (filter |(yes? (get (codes ($ :id)) :eligible)) south))
  (def others-i (count |(let [c (codes ($ :id))] (or (yes? (c :love)) (yes? (c :devotion)))) others))
  (print (string/format "  eligible, by others: %d; professing love or total devotion: %d" (length others) others-i))

  (spit (string dir "/chart.csv")
        (string "label,percent of dedications\n"
                (string/join (seq [[l k] :in [["Love or total devotion" I] ["Love" L] ["Total devotion" T]]]
                               (string l " (n=" n ")," (/ (math/round (* 1000 (/ k n))) 10)))
                             "\n")
                "\n"))
  (print "wrote " dir "/chart.csv"))
