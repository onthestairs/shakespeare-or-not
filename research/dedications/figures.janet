# Write the data for the study page's figures. Added after the result was
# reported; the breakdown by period was not registered.
#
# Writes, in figures/:
#   kinds.bars.csv        the 150 counted dedications, by what they profess
#   southampton.bars.csv  the share professing love or total devotion, in the
#                         150 and in the 14 by other writers to Southampton
#   periods.bars.csv      the same share in the 150, by period of five years
#
#   janet research/dedications/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/dedications")
(def periods [[1585 1589 "1585–89"] [1590 1594 "1590–94"] [1595 1599 "1595–99"] [1600 1605 "1600–05"]])

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

(defn- pct [k n] (string/format "%.0f" (* 100 (/ k n))))

(defn main [& _]
  (def cand (tabseq [r :in (ev/read-tsv (string dir "/candidates.tsv"))] (r :id) r))
  (def eligible (filter |(= "yes" ($ :eligible)) (ev/read-tsv (string dir "/codes.tsv"))))
  (defn southampton? [r] (= "yes" (get-in cand [(r :id) :southampton])))
  (defn love? [r] (= "yes" (r :love)))
  (defn devotion? [r] (= "yes" (r :devotion)))
  (defn either? [r] (or (love? r) (devotion? r)))
  (def counted (filter |(not (southampton? $)) eligible))
  (def to-s (filter southampton? eligible))
  (os/mkdir (string dir "/figures"))

  (spit-csv "kinds.bars.csv" "label,dedications"
            [["Love only" (count |(and (love? $) (not (devotion? $))) counted)]
             ["Total devotion only" (count |(and (devotion? $) (not (love? $))) counted)]
             ["Both" (count |(and (love? $) (devotion? $)) counted)]
             ["Neither" (count |(not (either? $)) counted)]])

  (defn share-row [label xs]
    (def k (count either? xs))
    [(string/format "%s (%d of %d)" label k (length xs)) (pct k (length xs))])
  (spit-csv "southampton.bars.csv" "label,percent"
            [(share-row "To other peers 1585–1605" counted)
             (share-row "To Southampton by others 1594–1614" to-s)])

  (spit-csv "periods.bars.csv" "label,percent"
            (seq [[lo hi label] :in periods]
              (share-row label (filter |(<= lo (scan-number (get-in cand [($ :id) :year])) hi) counted))))
  (print "wrote " dir "/figures"))
