# The terms of terms.tsv, the spelling rules, and the matcher, shared by
# weights.janet and the scripts that search the plays, so that both match
# in exactly the same way.
#
# Spelling. normalise repeats the rules of research/stylometry/prepare.janet,
# copied here unchanged: speakers, stage directions and notes are dropped;
# the line-break mark and the combining macron join words; ligatures and
# accents are reduced; "v" becomes "u" and "j" becomes "i". Words are then
# lower-cased. A word is a run of letters and apostrophes, so a hyphen splits
# it, and "|" marks the end of a sentence (. ? ! :).
#
# Matching. The words are read from left to right. At each word, the longest
# form in terms.tsv that starts there is taken, and the matcher moves past all
# its words, so that the words of a phrase are not matched again on their own
# ("action upon the case" is one match, of that term, not also one of
# "action"). A form of several words matches only consecutive words in one
# sentence. A term with no forms never matches.

(import ../ever-living/summarise :as ev)

(def terms-path "research/legal-vocabulary/terms.tsv")

(def- drop-parts (peg/compile ~(+ (* "<SPEAKER" (thru "</SPEAKER>"))
                                   (* "<STAGE" (thru "</STAGE>"))
                                   (* "<NOTE" (thru "</NOTE>")))))
(def- tags (peg/compile ~(* "<" (thru ">"))))

(def- replacements
  [["<L>" "\n<L>"] ["<L " "\n<L "] ["<P>" "\n<P>"] ["<P " "\n<P "]
   ["∣" ""] ["\xcc\x84" ""] ["&amp;" " and "] ["&lt;" " "] ["&gt;" " "] ["&" " and "]
   ["’" "'"] ["ſ" "s"] ["Ʋ" "U"] ["ʋ" "u"] ["æ" "ae"] ["Æ" "Ae"] ["œ" "oe"] ["Œ" "Oe"]
   ["á" "a"] ["à" "a"] ["â" "a"] ["ä" "a"] ["é" "e"] ["è" "e"] ["ê" "e"] ["ë" "e"]
   ["í" "i"] ["ì" "i"] ["î" "i"] ["ï" "i"] ["ó" "o"] ["ò" "o"] ["ô" "o"] ["ö" "o"]
   ["ú" "u"] ["ù" "u"] ["û" "u"] ["ü" "u"] ["ç" "c"] ["ñ" "n"]
   ["v" "u"] ["V" "U"] ["j" "i"] ["J" "I"]])

(def- words-peg
  (peg/compile ~(any (+ (<- (* (any "'") (range "az" "AZ") (any (+ (range "az" "AZ") "'"))))
                        (/ (set ".?!:") "|")
                        1))))

(defn normalise
  "The words of s, lower-cased, with \"|\" at sentence ends, as an array."
  [s]
  (var t (peg/replace-all drop-parts " " s))
  (each [a b] replacements (set t (string/replace-all a b t)))
  (set t (peg/replace-all tags " " t))
  (map string/ascii-lower (peg/match words-peg t)))

(defn load-terms
  "The rows of terms.tsv, and an index from each form's first word to
  [term words] pairs, longest form first."
  []
  (def rows (ev/read-tsv terms-path))
  (def index @{})
  (each r rows
    (unless (empty? (r :forms))
      (each f (string/split "|" (r :forms))
        (def ws (string/split " " f))
        (unless (index (ws 0)) (put index (ws 0) @[]))
        (array/push (index (ws 0)) [(r :term) ws]))))
  (eachp [_ fs] index (sort-by |(- (length ($ 1))) fs))
  [rows index])

(defn matches
  "Every match in the words ws, as [position term] pairs, in order."
  [index ws]
  (def out @[])
  (var i 0)
  (def n (length ws))
  (while (< i n)
    (var hit nil)
    (when-let [fs (index (ws i))]
      (each [term fw] fs
        (when (and (nil? hit)
                   (<= (+ i (length fw)) n)
                   (all |(= (fw $) (ws (+ i $))) (range (length fw))))
          (set hit [term (length fw)]))))
    (if hit
      (do (array/push out [i (hit 0)]) (+= i (hit 1)))
      (++ i)))
  out)
