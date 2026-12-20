# Count the Warwickshire words in every coded play, count the play's rare
# words, and draw the precision sample. Reads only the coded texts,
# codes.tsv, words.tsv, entries.tsv and the reference corpus.
#
# A play's words are those of its prepared text, read as one stream, so that
# a form of two words may run across a verse line but not across the end of
# a sentence ("|"). Matching is that of research/legal-vocabulary/terms.janet,
# with the forms of the kept words of words.tsv. The number of words
# excludes the sentence marks.
#
# Rare words. Every word that occurs in a play is looked up in the reference
# corpus (research/legal-vocabulary/reference.tsv, normalised as in
# terms.janet), and is rare if it occurs in at most 1% of the reference
# texts. A play's rare words are its rare words outside the matches, plus one
# for each match: a match of two words counts as one rare word, and a match
# of one word is rare already, since every form of a kept word is.
#
# Writes:
#   counts.tsv   for each play: words, rare words, matches, local matches
#                (of words whose entries are not flagged common), and the
#                rates W1 (matches per 1,000 rare words), W2 (matches per
#                10,000 words) and W3 (local matches per 1,000 rare words)
#   words-by-play.tsv  for each play and word matched, the number of matches
#   sample.tsv   200 matches drawn at random without replacement (seed
#                1582), in a random order, with the twenty words before the
#                match, the match and the twenty words after it, the first
#                200 characters of Northall's entry, and an empty column,
#                dialect, for the reading
#
#   janet research/dialect/count.janet   (from the project root)

(import ../ever-living/extract :as eebo)
(import ../ever-living/summarise :as ev)
(import ../legal-vocabulary/terms :as t)

(def dir "research/dialect")
(def corpus "corpora/eebo-tcp1")
(def share 0.01)
(def seed 1582)
(def sample-size 200)
(def context 20)
(def entry-chars 200)

(defn- file-id [path]
  (def base (string/slice path (+ 1 (last (string/find-all "/" path)))))
  (string/slice base 0 (string/find "." base)))

(defn- words-of [code]
  (def out @[])
  (each line (string/split "\n" (slurp (string dir "/build/texts/" code ".txt")))
    (each w (string/split " " line)
      (unless (empty? w) (array/push out (string/ascii-lower w)))))
  out)

(defn main [& _]
  (def kept (filter |(= "1" ($ :kept)) (ev/read-tsv (string dir "/words.tsv"))))
  (def local (tabseq [w :in kept] (w :word) (= "0" (w :common))))
  (def entry-of (tabseq [w :in kept] (w :word) (w :entry)))
  (def entry-text (tabseq [r :in (ev/read-tsv (string dir "/entries.tsv"))] (r :n) (r :text)))
  (def index @{})
  (each w kept
    (each f (string/split "|" (w :forms))
      (def ws (string/split " " f))
      (unless (index (ws 0)) (put index (ws 0) @[]))
      (array/push (index (ws 0)) [(w :word) ws])))
  (eachp [_ fs] index (sort-by |(- (length ($ 1))) fs))

  (def codes (map |($ :code) (ev/read-tsv (string dir "/codes.tsv"))))
  (def texts (tabseq [c :in codes] c (words-of c)))

  # Document frequency, in the reference corpus, of every word of the plays.
  (def vocab @{})
  (eachp [_ ws] texts (each w ws (unless (= "|" w) (put vocab w 0))))
  (def ref (tabseq [r :in (ev/read-tsv "research/legal-vocabulary/reference.tsv")] (r :id) true))
  (var n-ref 0)
  (each path (eebo/xml-files corpus)
    (when (ref (file-id path))
      (++ n-ref)
      (def raw (slurp path))
      (def body (string/slice raw (or (string/find "</HEADER>" raw) 0)))
      (each w (distinct (t/normalise body))
        (when (vocab w) (put vocab w (+ 1 (vocab w)))))
      (when (zero? (% n-ref 500)) (print n-ref " reference texts read") (flush))))
  (unless (= n-ref (length ref)) (errorf "found %d of the %d reference texts" n-ref (length ref)))
  (def limit (* share n-ref))
  (defn rare? [w] (<= (vocab w) limit))

  (def rows @[])
  (def by-word @[])
  (def found @[])
  (each c codes
    (def ws (texts c))
    (def n (count |(not= "|" $) ws))
    (def ms (t/matches index ws))
    # The positions inside matches: each match's length is that of the
    # longest of its word's forms that matches there, as the matcher takes.
    (def inside @{})
    (each [i word] ms
      (def len (or (some (fn [[w fw]]
                           (and (= w word)
                                (<= (+ i (length fw)) (length ws))
                                (all |(= (fw $) (ws (+ i $))) (range (length fw)))
                                (length fw)))
                         (index (ws i)))
                   1))
      (for k i (+ i len) (put inside k true)))
    (def rare-outside (count |(and (not (inside $)) (not= "|" (ws $)) (rare? (ws $))) (range (length ws))))
    (def rare (+ rare-outside (length ms)))
    (def m (length ms))
    (def m3 (count |(local ($ 1)) ms))
    (array/push rows [c n rare m m3
                      (string/format "%.3f" (if (> rare 0) (/ (* 1000 m) rare) 0))
                      (string/format "%.3f" (/ (* 10000 m) n))
                      (string/format "%.3f" (if (> rare 0) (/ (* 1000 m3) rare) 0))])
    (def per @{})
    (each [_ word] ms (put per word (+ 1 (get per word 0))))
    (each word (sorted (keys per)) (array/push by-word [c word (per word)]))
    (each [i word] ms
      (array/push found {:code c :word word
                       :before (string/join (array/slice ws (max 0 (- i context)) i) " ")
                       :after (string/join (array/slice ws i (min (length ws) (+ i 1 context))) " ")})))
  (spit (string dir "/counts.tsv")
        (string "code\twords\trare\tmatches\tlocal\tW1\tW2\tW3\n"
                (string/join (map |(string/join (map string $) "\t") rows) "\n") "\n"))
  (spit (string dir "/words-by-play.tsv")
        (string "code\tword\tmatches\n"
                (string/join (map |(string/join (map string $) "\t") by-word) "\n") "\n"))

  # A uniform sample without replacement: shuffle all the matches and take
  # the first 200, which are then in a random order.
  (def rng (math/rng seed))
  (def pool (array ;found))
  (loop [i :down-to [(- (length pool) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def x (pool i)) (put pool i (pool j)) (put pool j x))
  (def sample (array/slice pool 0 (min sample-size (length pool))))
  (defn entry-start [word]
    (def s (entry-text (entry-of word)))
    (string/slice s 0 (min entry-chars (length s))))
  (spit (string dir "/sample.tsv")
        (string "id\tcode\tword\tbefore\tfrom\tentry\tdialect\n"
                (string/join (seq [[i m] :pairs sample]
                               (string/format "S%03d\t%s\t%s\t%s\t%s\t%s\t" (+ i 1) (m :code) (m :word)
                                              (m :before) (m :after) (entry-start (m :word))))
                             "\n") "\n"))
  (printf "%d plays, %d matches; %d reference texts; %d in the precision sample"
          (length codes) (length found) n-ref (length sample)))
