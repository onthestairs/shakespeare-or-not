# Extract the headwords of Rastell's Exposition of certaine difficult and
# obscure words, and termes of the lawes (1595; EEBO-TCP A10426) from its
# table, in order. A gap in the transcription is kept as "•"; the mark of a
# word broken at a line end ("∣") is removed, joining the word. Writes
# headwords.tsv.
#
#   janet research/legal-vocabulary/headwords.janet   (from the project root)

(import ../ever-living/extract :as eebo)

(def corpus "corpora/eebo-tcp1")
(def id "A10426")
(def out-path "research/legal-vocabulary/headwords.tsv")

(def- item (peg/compile ~(* "<ITEM><HI>" (<- (to "</HI>")))))
(def- gap (peg/compile ~(* "<GAP" (thru ">"))))

(defn main [& _]
  (def path (or (find |(string/has-suffix? (string "/" id ".headed.xml") $) (eebo/xml-files corpus))
                (errorf "%s: not in the corpus" id)))
  (def raw (slurp path))
  (def body (string/slice raw (or (string/find "</HEADER>" raw) 0)))
  (def heads
    (seq [i :in (string/find-all "<ITEM><HI>" body)
          :let [[h] (peg/match item body i)
                w (->> h
                       (peg/replace-all gap "•")
                       (eebo/plain)
                       (string/replace-all "¶" "")
                       (string/replace-all "∣" "")
                       (string/trim))]
          :unless (empty? w)]
      w))
  (spit out-path (string "n\theadword\n"
                         (string/join (seq [[i w] :pairs heads] (string (+ i 1) "\t" w)) "\n") "\n"))
  (print (length heads) " headwords -> " out-path))
