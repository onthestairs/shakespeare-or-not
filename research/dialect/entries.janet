# Split the glossary of Northall's Warwickshire Word-Book (northall.txt, the
# OCR text of the Internet Archive's scan) into entries, mechanically, and
# flag each entry. Reads no play.
#
# The glossary runs from the line that starts the entry "A" to the line
# "APPENDIX". A new entry starts at each line that begins with a capitalised
# word, of up to four words, followed by a comma, a bracketed pronunciation
# or a bracketed number. Running heads ("Bat — Baulch 23", "24 Bauson — Bed
# of Beef") are skipped, and so are blank lines.
#
# Flags, on the entry's text:
#   var          "Var. pron." (or "Var, pron.")
#   shakespeare  Shakespeare's name, or the name or a common abbreviation of
#                one of his works (the list below), as whole words in the
#                lower-cased text with everything but letters made spaces;
#                a form ending in "*" matches any word it begins
#   common       "Common", "England" or "and elsewhere"
#
# Writes:
#   entries.tsv  n, line (in northall.txt), ocr (the headword as read),
#                var, shakespeare, common (1 or 0), text
#
#   janet research/dialect/entries.janet   (from the project root)

(def dir "research/dialect")

(def shakespeare-forms
  ["shakesp*" "shaksp*" "shak" "shaks"
   "much ado" "midsummer" "mids n" "mid n" "tempest" "temp" "winter s tale" "wint t"
   "othel*" "oth" "lear" "hamlet" "haml" "macbeth" "macb" "cymbeline" "cymb"
   "coriolanus" "coriol*" "venus and adonis" "ven and ad" "lucrece" "lucr" "sonnets"
   "love s labour*" "love s lab" "l l l" "merry wives" "m w w" "merry w"
   "merchant of venice" "merch*" "twelfth night" "tw n" "as you like it" "a y l"
   "troilus" "troil*" "timon" "tim" "titus" "tit and" "julius caesar" "jul c" "jul caes"
   "antony and cleopatra" "ant and cl*" "romeo" "rom and" "hen iv" "hen v" "hen vi"
   "hen viii" "henry iv" "henry v" "henry vi" "henry viii" "rich ii" "rich iii"
   "richard ii" "richard iii" "king john" "k john" "measure for measure" "meas"
   "taming of the shrew" "tam of shr*" "shrew" "two gentlemen" "two gent" "t g v"
   "all s well" "comedy of errors" "com of err*" "pericles" "pericl*"])

(def- entry-start
  (peg/compile ~(* (range "AZ") (any (+ (range "az" "AZ") (set "'-")))
                   (between 0 3 (* " " (some (+ (range "az" "AZ") (set "'-")))))
                   (+ "," " [" (* " (" (range "09"))))))

(def- running-head
  (peg/compile ~(+ (* (some (range "09")) " " (to "—"))
                   (* (to "—") (to (* " " (some (range "09")) (any " ") -1))))))

(defn- words-of [s]
  (string/split " " (string/trim (peg/replace-all ~(some (if-not (range "az") 1)) " " (string/ascii-lower s)))))

(defn- form-matches? [ws form]
  (def fw (string/split " " form))
  (def n (length fw))
  (defn word-ok [w f]
    (if (string/has-suffix? "*" f)
      (string/has-prefix? (string/slice f 0 -2) w)
      (= w f)))
  (some (fn [i] (all |(word-ok (ws (+ i $)) (fw $)) (range n)))
        (range (max 0 (+ 1 (- (length ws) n))))))

(defn shakespeare? [text]
  (def ws (words-of text))
  (truthy? (some |(form-matches? ws $) shakespeare-forms)))

(defn- flag [b] (if b "1" "0"))

(defn main [& _]
  (def lines (string/split "\n" (slurp (string dir "/northall.txt"))))
  (def from (find-index |(string/has-prefix? "A, pron." $) lines))
  (def to (find-index |(= "APPENDIX" (string/trim $)) lines))
  (def entries @[])
  (loop [i :range [from to]
         :let [l (string/trim (lines i))]
         :unless (or (empty? l) (peg/match running-head l))]
    (if-let [_ (peg/match entry-start l)]
      (array/push entries @{:line (+ i 1)
                            :ocr (string/trim (first (peg/match ~(<- (to (+ "," " [" " ("))) l)))
                            :text @[l]})
      (when-let [e (last entries)] (array/push (e :text) l))))
  (spit (string dir "/entries.tsv")
        (string "n\tline\tocr\tvar\tshakespeare\tcommon\ttext\n"
                (string/join
                  (seq [[k e] :pairs entries
                        :let [t (string/replace-all "\t" " " (string/join (e :text) " "))]]
                    (string/join [(string (+ k 1)) (string (e :line)) (e :ocr)
                                  (flag (peg/find ~(* "Var" (set ".,") (any " ") "pron") t))
                                  (flag (shakespeare? t))
                                  (flag (peg/find ~(+ "Common" "England" "and elsewhere") t))
                                  t] "\t"))
                  "\n")
                "\n"))
  (printf "%d entries; %d var, %d shakespeare, %d common"
          (length entries)
          (count |(peg/find ~(* "Var" (set ".,") (any " ") "pron") (string/join ($ :text) " ")) entries)
          (count |(shakespeare? (string/join ($ :text) " ")) entries)
          (count |(peg/find ~(+ "Common" "England" "and elsewhere") (string/join ($ :text) " ")) entries)))
