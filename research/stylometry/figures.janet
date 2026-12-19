# Write the data for the study page's figures from key.tsv and the results
# of analyse.janet, at the primary setting. Added after the result was
# reported; these figures draw on no measure that was not registered.
#
# Writes, in figures/:
#   authors.grid.csv        for each author, the authors of his plays' nearest
#                           neighbours (M1 broken down by author)
#   shuffles.histogram.csv  M1 in each of the 10,000 shuffles of M4, in 1%
#                           bins, and the observed M1
#   sections.strips.csv     the nearest author of each 5,000-word section of
#                           every test play, in the order of plays.tsv
#   settings.lines.csv      M1, M2 and M6 at every registered setting
#
#   janet research/stylometry/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/stylometry")
(def primary "500")
(def seed 1623)
(def shuffles 10000)
(def sh "Shakespeare")

# Short names for the test plays.
(def short
  {"A11954#4" "Measure for Measure" "A11954#12" "All's Well" "A11954#31" "Macbeth"
   "A11954#20" "1 Henry VI" "A11954#21" "2 Henry VI" "A11954#22" "3 Henry VI"
   "A11954#24" "Henry VIII" "A11954#27" "Titus Andronicus (F)" "A11954#29" "Timon of Athens"
   "A00969" "Two Noble Kinsmen" "A12024" "Pericles" "A12017" "Titus Andronicus (Q1)"
   "A11994" "Richard II (1597)" "A12001" "Richard III (1597)" "A11966" "1 Henry IV (1598)"
   "A68726" "Love's Labour's Lost (1598)" "A11974" "2 Henry IV (1600)"
   "A68727" "Merchant of Venice (1600)" "A11989" "Midsummer Night's Dream (1600)"
   "A11991" "Much Ado (1600)" "A11978" "King Lear (1608)" "A12021" "Troilus (1609)"
   "A11992" "Othello (1622)" "A12010" "Romeo and Juliet (1597)" "A11959" "Hamlet (1603)"
   "A11975" "Henry V (1600)" "A11983" "Merry Wives (1602)" "A68931" "The Contention (1600)"
   "A10726" "The True Tragedy (1595)" "A12023" "The London Prodigal" "A11264" "The Puritan"
   "A12030" "A Yorkshire Tragedy" "A11262" "Locrine" "A11265" "Thomas Lord Cromwell"
   "A21136" "Merry Devil of Edmonton" "A41993" "Mucedorus" "A57763" "Birth of Merlin"
   "A68278" "Troublesome Reign of John" "A21328" "Fair Em" "A13358" "Taming of a Shrew"
   "A20951" "Arden of Faversham" "A13843" "The Revenger's Tragedy" "A07495" "Family of Love"
   "A07023" "Dido Queen of Carthage" "A49479" "Lust's Dominion" "A02070" "George a Greene"
   "A69121" "Clyomon and Clamydes" "A01911" "Sir Giles Goosecap" "A50787" "Anything for a Quiet Life"})

(defn- group [unit author]
  (cond
    (string/has-prefix? "A11954#" unit) "Folio plays not in the main set"
    (index-of unit ["A00969" "A12024" "A12017"]) "Other collaborations"
    (= author "Shakespeare (good quarto)") "Good quartos"
    (string/find "bad or reported" author) "Bad or reported quartos"
    (string/has-prefix? "apocrypha" author) "Shakespeare apocrypha"
    "Other disputed plays"))

(defn- shuffle! [arr rng]
  (loop [i :down-to [(- (length arr) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (arr i))
    (put arr i (arr j))
    (put arr j t))
  arr)

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

(defn main [& _]
  (def plays (ev/read-tsv (string dir "/plays.tsv")))
  (def key (tabseq [r :in (ev/read-tsv (string dir "/key.tsv"))] (r :code) r))
  (def by-unit (tabseq [r :in (values key)] (r :unit) r))
  (defn author [code] ((key code) :author))
  (def nn-all (ev/read-tsv (string dir "/results/nn.tsv")))
  (def nn (filter |(= primary ($ :n)) nn-all))
  (def nearest (tabseq [r :in nn :when (= "play" (r :kind))] (r :item) (r :nearest)))
  (def main-codes (sorted (seq [r :in (values key) :when (= "main" (r :set))] (r :code))))
  (def authors (distinct (seq [p :in plays :when (= "main" (p :set))] (p :author))))
  (os/mkdir (string dir "/figures"))

  # The grid: every non-empty cell, and the diagonal, row by row.
  (def cells @{})
  (each c main-codes
    (def k [(author c) (author (nearest c))])
    (put cells k (+ 1 (get cells k 0))))
  (spit-csv "authors.grid.csv" "Author of the play,Author of its nearest play,Plays"
            (seq [a :in authors b :in authors
                  :when (or (= a b) (cells [a b]))]
              [a b (get cells [a b] 0)]))

  # The shuffles, drawn exactly as score.janet draws them at each setting.
  (def labels (map author main-codes))
  (def index (tabseq [[i c] :pairs main-codes] c i))
  (def m1 (* 100 (/ (count |(= (author $) (author (nearest $))) main-codes) (length main-codes))))
  (def rng (math/rng seed))
  (def shuffled (array ;labels))
  (def bins @{})
  (var top 0)
  (for _ 0 shuffles
    (shuffle! shuffled rng)
    (var s 0)
    (eachp [i c] main-codes
      (when (= (shuffled i) (shuffled (index (nearest c)))) (++ s)))
    (def v (* 100 (/ s (length main-codes))))
    (set top (max top v))
    (def b (math/floor v))
    (put bins b (+ 1 (get bins b 0))))
  (spit-csv "shuffles.histogram.csv" "Plays nearest a play by the same author (%),Shuffles,"
            [;(seq [b :in (sorted (keys bins))] [b (bins b) ""])
             [(string/format "%.1f" m1) "" (string/format "Observed: %.1f%%" m1)]])
  (print (string/format "shuffles: highest %.1f%%; observed %.1f%%" top m1))

  # The strips: test plays in the order of plays.tsv, under group headings.
  (def secs (seq [r :in nn :when (= "section" (r :kind))] r))
  (def rows @[])
  (var current nil)
  (each p plays
    (when (= "test" (p :set))
      (def r (by-unit (p :unit)))
      (def g (group (p :unit) (r :author)))
      (unless (= g current) (array/push rows [g "" "" ""]) (set current g))
      (def mine (sort-by |(scan-number (last (string/split "." ($ :item))))
                         (filter |(= (r :code) ($ :play)) secs)))
      (eachp [i s] mine
        (def a (author (s :nearest)))
        (array/push rows [(or (short (p :unit)) (errorf "%s: no short name" (p :unit))) (+ i 1) a (if (= a sh) 1 0)]))))
  (spit-csv "sections.strips.csv" "Play,Section,Nearest author,Shade" rows)

  # The measures by setting.
  (def main? (tabseq [c :in main-codes] c true))
  (def lines @[])
  (each n ["100" "200" "300" "500" "1000" "2000"]
    (def near (tabseq [r :in nn-all :when (= n (r :n)) :when (= "play" (r :kind))] (r :item) (r :nearest)))
    (def secs (seq [r :in nn-all :when (= n (r :n)) :when (= "section" (r :kind)) :when (main? (r :play))] r))
    (defn share [xs ok?] (string/format "%.1f" (* 100 (/ (count ok? xs) (length xs)))))
    (array/push lines
      [n "M1: plays nearest their own author" (share main-codes |(= (author $) (author (near $))))]
      [n "M2: Shakespeare's plays nearest his own" (share (filter |(= sh (author $)) main-codes) |(= sh (author (near $))))]
      [n "M6: sections nearest their own author" (share secs |(= (author ($ :play)) (author ($ :nearest))))]))
  (spit-csv "settings.lines.csv" "Most frequent words,Series,Percent" lines)
  (print (string/format "wrote %s/figures" dir)))
