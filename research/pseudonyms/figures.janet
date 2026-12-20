# Write the data for the study page's figures. Added after the result was
# reported; the breakdown by decade was not registered.
#
# Writes, in figures/:
#   genres.bars.csv    the share of each genre's books under each kind of
#                      name
#   decades.lines.csv  the share of each decade's books under the writer's
#                      own name, initials only, or no name
#
#   janet research/pseudonyms/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/pseudonyms")
(def kinds [["named" "own name"] ["initials" "initials only"] ["none" "no name"] ["invented" "an invented name"]])
(def genres [["literary" "Literary"] ["controversy" "Controversy"] ["other" "Other"]])

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

(defn- pct [k n] (string/format "%.0f" (* 100 (/ k n))))

(defn main [& _]
  (def year (tabseq [r :in (ev/read-tsv (string dir "/sample.tsv"))] (r :id) (scan-number (r :year))))
  (def codes (filter |(not= "official" ($ :code)) (ev/read-tsv (string dir "/codes.tsv"))))
  (os/mkdir (string dir "/figures"))

  (spit-csv "genres.bars.csv" "label,percent"
            (seq [[g gl] :in genres
                  :let [xs (filter |(= g ($ :genre)) codes)]
                  [k kl] :in kinds
                  :let [n (count |(= k ($ :code)) xs)]]
              [(string/format "%s: %s (%d of %d)" gl kl n (length xs)) (pct n (length xs))]))

  (def decades (sorted (distinct (map |(* 10 (math/floor (/ (year ($ :id)) 10))) codes))))
  (spit-csv "decades.lines.csv" "Decade,Name,Percent of books"
            (seq [[k kl] :in (array/slice kinds 0 3)
                  d :in decades
                  :let [xs (filter |(= d (* 10 (math/floor (/ (year ($ :id)) 10)))) codes)]]
              [(string d "s") kl (pct (count |(= k ($ :code)) xs) (length xs))]))
  (print "wrote " dir "/figures"))
