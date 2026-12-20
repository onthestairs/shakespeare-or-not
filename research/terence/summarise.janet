# Read the codes and compute the registered measures: M, the distinct modern
# writers other than Shakespeare compared with Terence; X, the comparisons
# that also refer to the story; the passages that tell the story, by use;
# and all mentions of Terence, by decade. Judges P1-P3 and the outcome under
# the registered table.
#
# Writes:
#   results/summary.txt  the measures, the predictions and the outcome
#   chart.csv            the mentions of Terence in each decade (S3)
#
#   janet research/terence/summarise.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/terence")

(defn main [& _]
  (def codes (ev/read-tsv (string dir "/codes.tsv")))
  (def matches (tabseq [k :in ["s1" "s2" "s3"] r :in (ev/read-tsv (string dir "/" k ".tsv"))] (r :id) r))
  (def comps (filter |(= "yes" ($ :comparison)) codes))
  (def writers (distinct (mapcat |(map string/trim (string/split ";" ($ :writer))) comps)))
  (def m (length (filter |(not= "Shakespeare" $) writers)))
  (def x (count |(= "yes" ($ :story)) comps))
  # A passage found by two searches is one passage. No text tells the story
  # twice, so a passage is known by its text.
  (defn passage [r] ((matches (r :id)) :text))
  (def stories (seq [r :in codes :when (= "yes" (r :story))] r))
  (def tellings (tabseq [r :in stories] (passage r) r))
  (def uses @{})
  (eachp [_ r] tellings (put uses (r :use) (+ 1 (get uses (r :use) 0))))
  (def decades @{})
  (each r (ev/read-tsv (string dir "/s3.tsv"))
    (def d (* 10 (div (scan-number (r :year)) 10)))
    (put decades d (+ 1 (get decades d 0))))
  (def p1 (>= m 5))
  (def p2 (= x 0))
  (def p3 (> (length tellings) 0))
  (def outcome
    (cond (>= x 1) "X is 1 or more: #57 is raised to moderate."
          (>= m 5) "X is 0 and M is 5 or more: #57 is lowered to negligible."
          "X is 0 and M is less than 5: #57 stays weak."))
  (def out @[])
  (defn line [& xs] (array/push out (string ;xs)))
  (line (string/format "Matches read: %d (S1 %d, S2 %d, S3 %d)." (length codes)
                       ;(map (fn [k] (count |(= k ($ :search)) codes)) ["s1" "s2" "s3"])))
  (line (string/format "Passages comparing a modern writer with Terence: %d. Writers: %s." (length comps) (string/join writers ", ")))
  (line (string/format "M = %d; X = %d." m x))
  (line (string/format "Texts telling the story: %d (%s)."
                       (length tellings)
                       (string/join (seq [[u n] :in (sort (pairs uses))] (string u " " n)) ", ")))
  (each [_ r] (sort-by |((matches (($ 1) :id)) :year) (pairs tellings))
    (def t (matches (r :id)))
    (line (string/format "  %s %s, %s: %s" (t :year) (t :author) (string/slice (t :title) 0 (min 50 (length (t :title)))) (r :use))))
  (line "")
  (line "P1 " (if p1 "holds" "fails") ". P2 " (if p2 "holds" "fails") ". P3 " (if p3 "holds" "fails") ".")
  (line outcome)
  (os/mkdir (string dir "/results"))
  (spit (string dir "/results/summary.txt") (string (string/join out "\n") "\n"))
  (spit (string dir "/chart.csv")
        (string "label,mentions of Terence\n"
                (string/join (seq [d :in (sorted (keys decades))]
                               (string/format (if (= d 1650) "%d,%d" "%ds,%d") d (decades d)))
                             "\n") "\n"))
  (print (string/join out "\n")))
