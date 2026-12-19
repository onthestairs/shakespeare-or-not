# Read plays.tsv, draw at most 12 main-set plays for each author but
# Shakespeare (seed 1623), extract the spoken words of every play used, apply
# the registered spelling rules, and write each play under a random code.
#
# Writes:
#   build/texts/<code>.txt  one verse line or paragraph per line; words are
#                           separated by spaces, and "|" marks the end of a
#                           sentence (. ? ! :)
#   codes.tsv               code and set (main or test) only
#   key.tsv                 code, unit, set, author, title: read only by score.janet
#
#   janet research/stylometry/prepare.janet   (from the project root)

(import ../ever-living/extract :as eebo)
(import ../ever-living/summarise :as ev)

(def corpus "corpora/eebo-tcp1")
(def dir "research/stylometry")
(def seed 1623)
(def max-plays 12)
(def uncapped "Shakespeare")

(defn- shuffle! [arr rng]
  # Fisher-Yates.
  (loop [i :down-to [(- (length arr) 1) 1]]
    (def j (math/rng-int rng (+ i 1)))
    (def t (arr i))
    (put arr i (arr j))
    (put arr j t))
  arr)

(defn- file-id [path]
  (def base (string/slice path (+ 1 (last (string/find-all "/" path)))))
  (string/slice base 0 (string/find "." base)))

(defn- play-text
  "The text of unit u (\"A12345\", or \"A12345#n\" for the nth play in a volume)."
  [raw u]
  (def body (string/slice raw (or (string/find "</HEADER>" raw) 0)))
  (def [_ n] (string/split "#" u))
  (if (nil? n)
    body
    (do
      # Plays are numbered among the divisions marked as plays that contain
      # speeches: a volume may begin with an empty one for its general title.
      (def divs (seq [i :in (string/find-all "<DIV1 TYPE=\"play\"" body)
                      :let [d (string/slice body i (or (string/find "<DIV1 " body (+ i 1)) (length body)))]
                      :when (string/find "<SP>" d)]
                  d))
      (or (get divs (- (scan-number n) 1)) (errorf "%s: no play %s in the volume" u n)))))

(defn- speeches
  "The contents of every <SP> element in s."
  [s]
  (def out @[])
  (var at 0)
  (while (def i (string/find "<SP" s at))
    (def c (get s (+ i 3)))
    (if (or (= c (chr ">")) (= c (chr " ")))
      (let [k (or (string/find "</SP>" s i) (length s))]
        (array/push out (string/slice s i k))
        (set at k))
      (set at (+ i 3))))
  out)

(def- drop-parts (peg/compile ~(+ (* "<SPEAKER" (thru "</SPEAKER>"))
                                   (* "<STAGE" (thru "</STAGE>"))
                                   (* "<NOTE" (thru "</NOTE>")))))
(def- tags (peg/compile ~(* "<" (thru ">"))))

# Applied in order, before the tags are removed. Line and paragraph starts
# become newlines; the line-break mark and the combining macron join words.
(def- replacements
  [["<L>" "\n<L>"] ["<L " "\n<L "] ["<P>" "\n<P>"] ["<P " "\n<P "]
   ["∣" ""] ["\xcc\x84" ""] ["&amp;" " and "] ["&lt;" " "] ["&gt;" " "] ["&" " and "]
   ["’" "'"] ["ſ" "s"] ["Ʋ" "U"] ["ʋ" "u"] ["æ" "ae"] ["Æ" "Ae"] ["œ" "oe"] ["Œ" "Oe"]
   ["á" "a"] ["à" "a"] ["â" "a"] ["ä" "a"] ["é" "e"] ["è" "e"] ["ê" "e"] ["ë" "e"]
   ["í" "i"] ["ì" "i"] ["î" "i"] ["ï" "i"] ["ó" "o"] ["ò" "o"] ["ô" "o"] ["ö" "o"]
   ["ú" "u"] ["ù" "u"] ["û" "u"] ["ü" "u"] ["ç" "c"] ["ñ" "n"]
   ["v" "u"] ["V" "U"] ["j" "i"] ["J" "I"]])

(def- line-words
  (peg/compile ~(any (+ (<- (* (any "'") (range "az" "AZ") (any (+ (range "az" "AZ") "'"))))
                        (/ (set ".?!:") "|")
                        1))))

(defn- normalise
  "Lines of words, case kept, from the contents of one speech."
  [sp]
  (var s (peg/replace-all drop-parts " " sp))
  (each [a b] replacements (set s (string/replace-all a b s)))
  (set s (peg/replace-all tags " " s))
  (seq [l :in (string/split "\n" s)
        :let [ws (peg/match line-words l)]
        :when (some |(not= "|" $) ws)]
    (string/join ws " ")))

(defn main [& _]
  (def plays (ev/read-tsv (string dir "/plays.tsv")))
  (def rng (math/rng seed))

  # The cap: for each author with more than 12 main-set plays, in the order of
  # plays.tsv, shuffle that author's plays and keep the first 12.
  (def by-author @{})
  (def authors @[])
  (each p plays
    (when (= "main" (p :set))
      (unless (by-author (p :author)) (array/push authors (p :author)) (put by-author (p :author) @[]))
      (array/push (by-author (p :author)) p)))
  (def kept @{})
  (each a authors
    (def ps (array ;(by-author a)))
    (when (and (not= a uncapped) (> (length ps) max-plays))
      (shuffle! ps rng)
      (array/remove ps max-plays (- (length ps) max-plays)))
    (each p ps (put kept (p :unit) true)))
  (def used (filter |(or (= "test" ($ :set)) (kept ($ :unit))) plays))

  (def files (tabseq [f :in (eebo/xml-files corpus)] (file-id f) f))
  (when (empty? files) (error "no XML files: run nu research/fetch-eebo-tcp1.nu first"))

  (shuffle! used rng)
  (os/mkdir (string dir "/build"))
  (os/mkdir (string dir "/build/texts"))
  (def codes @[])
  (def key @[])
  (eachp [i p] used
    (def code (string/format "P%03d" (+ i 1)))
    (def id (first (string/split "#" (p :unit))))
    (def raw (slurp (or (files id) (errorf "%s: not in the corpus" id))))
    (def lines (mapcat normalise (speeches (play-text raw (p :unit)))))
    (when (empty? lines) (errorf "%s: no speeches found" (p :unit)))
    (spit (string dir "/build/texts/" code ".txt") (string (string/join lines "\n") "\n"))
    (array/push codes (string code "\t" (p :set)))
    (array/push key (string/join [code (p :unit) (p :set) (p :author) (p :title)] "\t")))
  (spit (string dir "/codes.tsv") (string "code\tset\n" (string/join (sort codes) "\n") "\n"))
  (spit (string dir "/key.tsv") (string "code\tunit\tset\tauthor\ttitle\n" (string/join (sort key) "\n") "\n"))
  (print (string/format "%d plays in plays.tsv; %d used (%d main, %d test); texts in %s/build/texts"
                        (length plays) (length used)
                        (count |(= "main" ($ :set)) used) (count |(= "test" ($ :set)) used) dir)))
