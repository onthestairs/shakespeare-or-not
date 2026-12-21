# Make the raters' sheets: each argument's number, title, text and refutation,
# with the other header fields and every sentence about its rating removed,
# by the rule in STUDY.txt. Every removed sentence is listed.
#
# Writes:
#   sheets.txt   all the sheets, in order of number
#   removed.tsv  argument, sentence
#
#   janet research/rating-audit/blind.janet   (from the project root)

(def dir "research/rating-audit")
(def scale ["strong" "moderate" "weak" "negligible"])
(def words ["rated" "strength" "lowered" "raised" "stays" "the table"])

# Decisions taken after the first run of this script, before any rating, and
# reported under Departures in STUDY.txt. The registration defines the
# sentences to remove as those that state, propose or discuss the rating; its
# word list misses two such sentences and catches one that is not.
(def keep-anyway ["The \"Prince Tudor\" theory holds"])
(def remove-also ["The rating rests"])

(defn- tokens [l]
  (peg/match ~(any (+ (<- (some (range "az"))) 1)) l))

(defn- listed? [s]
  (def l (string/ascii-lower s))
  (def ts (string/join (tokens l) " "))
  (or (some |(string/find (string " " $ " ") (string " " ts " ")) words)
      (some |(string/find (string "_" $ "_") l) scale)
      (some |(or (string/find (string "would be " $) l) (string/find (string "is set at " $) l)) scale)))

(defn- rating-sentence?
  "Whole words only: \"commemorated\" does not contain the word \"rated\"."
  [s]
  (cond
    (some |(string/has-prefix? $ s) keep-anyway) false
    (some |(string/has-prefix? $ s) remove-also) true
    (listed? s)))

(defn- sentences
  "Split a paragraph after . ? or ! followed by a space."
  [p]
  (def out @[])
  (var start 0)
  (var i 0)
  (while (< i (length p))
    (when (and (index-of (p i) [(chr ".") (chr "?") (chr "!")])
               (< (+ i 1) (length p)) (= (p (+ i 1)) (chr " ")))
      (array/push out (string/slice p start (+ i 1)))
      (set start (+ i 2)))
    (++ i))
  (when (< start (length p)) (array/push out (string/slice p start)))
  out)

(defn main [& _]
  (def files (sorted (filter |(string/has-suffix? ".txt" $) (os/dir "arguments"))))
  (def sheet @"")
  (def removed @["argument\tsentence"])
  (each f files
    (def text (slurp (string "arguments/" f)))
    (def [head body] (let [i (string/find "\n\n" text)] [(string/slice text 0 i) (string/slice text (+ i 2))]))
    (def fields (tabseq [l :in (string/split "\n" head) :let [i (string/find ": " l)]]
                  (string/slice l 0 i) (string/slice l (+ i 2))))
    (def n (fields "Argument"))
    (buffer/push sheet "=== Argument " n ": " (fields "Title") "\n\n")
    (each p (string/split "\n\n" (string/trimr body))
      (if (or (string/has-prefix? "== " p) (string/has-prefix? "chart: " p))
        (buffer/push sheet p "\n\n")
        (do
          (def kept (seq [s :in (sentences p)]
                      (if (rating-sentence? s)
                        (do (array/push removed (string n "\t" (string/replace-all "\t" " " s))) nil)
                        s)))
          (def kept (filter identity kept))
          (unless (empty? kept) (buffer/push sheet (string/join kept " ") "\n\n"))))))
  (spit (string dir "/sheets.txt") sheet)
  (spit (string dir "/removed.tsv") (string (string/join removed "\n") "\n"))
  (printf "%d arguments; %d sentences removed" (length files) (- (length removed) 1)))
