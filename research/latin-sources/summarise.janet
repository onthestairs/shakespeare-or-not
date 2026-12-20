# Read the codes and compute the registered measures: S, the works named as
# grammar-school reading; the authors so named, for P2; and, for each work,
# the passages coded "work", by kind and decade, and the texts they are in.
# Also lists, from their titles, the texts in Phase I by Plautus, Ovid or
# Juvenal dated before the Shakespeare work that uses each work (reported, not
# scored). Judges P1-P2 and the outcome under the registered table.
#
# Writes:
#   results/summary.txt  the measures, the predictions and the outcome
#   chart.csv            the passages naming each work as school reading
#
#   janet research/latin-sources/summarise.janet [corpus-dir]   (from the project root)

(import ../ever-living/summarise :as ev)
(import ../ever-living/extract :as eebo)

(def dir "research/latin-sources")
(def corpus "corpora/eebo-tcp1")

# Work, short name, author, and the date of the Shakespeare work that uses it.
(def works
  [["L1" "Menaechmi" "plautus" 1594]
   ["L2" "Amphitruo" "plautus" 1594]
   ["L3" "Mostellaria" "plautus" 1594]
   ["L4" "Fasti" "ovid" 1594]
   ["L5" "Metamorphoses" "ovid" 1595]
   ["L6" "Amores" "ovid" 1593]
   ["L7" "Juvenal's Satires" "juvenal" 1600]])

(def author-of (tabseq [[w _ a _] :in works] w a))

(defn- tag-content [s tag]
  (def u (string/ascii-upper s))
  (when-let [i (string/find (string "<" tag) u)
             j (string/find ">" s i)
             k (string/find (string "</" tag ">") u j)]
    (string/slice s (+ j 1) k)))

(defn- editions
  "Texts whose author begins Plautus, Ovid or Juvenal, dated 1600 or earlier."
  [dir-in]
  (seq [path :in (eebo/xml-files dir-in)
        :let [raw (slurp path)
              {:title title :year year} (eebo/header raw)
              who (eebo/plain (or (tag-content (or (tag-content raw "SOURCEDESC") "") "AUTHOR") ""))
              a (cond (string/has-prefix? "Plautus" who) "plautus"
                      (string/has-prefix? "Ovid" who) "ovid"
                      (string/has-prefix? "Juvenal" who) "juvenal")]
        :when (and a year (<= year 1600))]
    {:author a :year year :text (first (string/split "." (last (string/split "/" path)))) :title (eebo/short-title title)}))

(defn main [_ &opt dir-in]
  (def codes (ev/read-tsv (string dir "/codes.tsv")))
  (def matches (tabseq [k :in ["s1" "s2"] r :in (ev/read-tsv (string dir "/" k ".tsv"))] (r :id) r))
  (def named (filter |(= "work" ($ :code)) codes))
  (def by-work (group-by |($ :work) named))
  (def s (count |(by-work ($ 0)) works))
  (defn author [r]
    (if (author-of (r :matched)) (author-of (r :matched)) (r :matched)))
  (def authors (distinct (seq [r :in codes :when (or (= "work" (r :code)) (= "author" (r :code)))]
                           (if (= "work" (r :code)) (author-of (r :work)) (author r)))))
  (def p1 (>= s 5))
  (def p2 (all |(find (fn [a] (= a $)) authors) ["plautus" "ovid" "juvenal"]))
  (def outcome
    (cond (>= s 5) "S is 5 or more: #16 is lowered to negligible."
          (>= s 2) "S is from 2 to 4: #16 stays weak."
          "S is 0 or 1: #16 is raised to moderate."))
  (def eds (editions (or dir-in corpus)))
  (def out @[])
  (defn line [& xs] (array/push out (string ;xs)))
  (line (string/format "Matches read: %d (S1 %d, S2 %d). Coded work %d, author %d, no %d."
                       (length codes)
                       ;(map (fn [k] (count |(= k ($ :search)) codes)) ["s1" "s2"])
                       ;(map (fn [k] (count |(= k ($ :code)) codes)) ["work" "author" "no"])))
  (line "")
  (each [w name a date] works
    (def rs (get by-work w []))
    (line (string/format "%s %s: %d passages naming it as school reading." w name (length rs)))
    (unless (empty? rs)
      (def kinds (frequencies (map |($ :kind) rs)))
      (def decades (frequencies (map |(string (* 10 (div (scan-number ((matches ($ :id)) :year)) 10)) "s") rs)))
      (def texts (distinct (map |(let [m (matches ($ :id))] (string (m :year) " " (m :text) " " (first (string/split "," (m :author))))) rs)))
      (line "  kinds: " (string/join (seq [[k n] :in (sort (pairs kinds))] (string k " " n)) ", "))
      (line "  decades: " (string/join (seq [[d n] :in (sort (pairs decades))] (string d " " n)) ", "))
      (line "  texts: " (string/join (sorted texts) "; ")))
    (def before (filter |(and (= a ($ :author)) (< ($ :year) date)) eds))
    (line (string/format "  texts in Phase I by %s dated before %d: %d" a date (length before)))
    (each e (sort-by |($ :year) before)
      (line "    " (string (e :year)) " " (e :text) " " (e :title))))
  (line "")
  (line "Authors named as school reading: " (string/join (sorted authors) ", ") ".")
  (line (string/format "S = %d." s))
  (line "P1 " (if p1 "holds" "fails") ". P2 " (if p2 "holds" "fails") ".")
  (line outcome)
  (os/mkdir (string dir "/results"))
  (spit (string dir "/results/summary.txt") (string (string/join out "\n") "\n"))
  (spit (string dir "/chart.csv")
        (string "label,passages naming the work as school reading\n"
                (string/join (seq [[w name _ _] :in works] (string/format "%s %s,%d" w name (length (get by-work w [])))) "\n")
                "\n"))
  (print (string/join out "\n")))
