# Find the registered names in EEBO-TCP Phase I texts dated 1588-1640, with
# how the two elements are joined: solid, hyphen, space, or broken at a line
# end ("∣"). Writes matches.tsv with twelve words of context either side.
#
#   janet research/hyphenation/extract.janet   (from the project root)

(import ../ever-living/extract :as eebo)

(def corpus "corpora/eebo-tcp1")
(def out-path "research/hyphenation/matches.tsv")
(def first-year 1588)
(def last-year 1640)
(def context-words 12)

(def spear ~(* "sp" "e" (? "a") "r" (? "e")))

# [name group first-element second-element], all lower case.
(def names
  [["Shakespeare" "shakespeare" ~(* "shak" (? "e")) spear]
   ["Breakspeare" "real" ~(* "bre" (? "a") "k" (? "e")) spear]
   ["Wagstaffe" "real" "wag" ~(* "staf" (? "f") (? "e"))]
   ["Turnbull" "real" ~(* "turn" (? "e")) ~(* "bul" (? "l"))]
   ["Whitgift" "real" ~(* "whit" (? "e")) ~(* "gift" (? "e"))]
   ["Fairfax" "real" ~(* "fa" (? (set "iy")) "r" (? "e")) "fax"]
   ["Lovelace" "real" ~(* "lo" (set "uv") "e") "lace"]
   ["Littleton" "real" ~(* "lit" (? "t") (+ "le" "el")) "ton"]
   ["Wingfield" "real" "wing" ~(* (+ "feild" "field") (? "e"))]
   ["Marprelate" "pseudonym" "mar" "prelate"]
   ["Marmartin" "pseudonym" "mar" "martin"]
   ["Telltroth" "pseudonym" ~(* "tel" (? "l")) "troth"]
   ["Curryknave" "pseudonym" ~(* "curr" (+ "ie" "y" "i")) ~(* "kna" (set "uv") "e")]])

(def- letter ~(+ (range "az") (range "\x80\xff")))

(defn- name-peg [a b]
  (peg/compile
    ~(* (! (> -1 ,letter))
        (<- ,a)
        (+ (/ (* (? "-") (any " ") "∣" (any " ")) "break")
           (/ "-" "hyphen")
           (/ (some " ") "space")
           (/ "" "solid"))
        (<- ,b)
        (? (+ "'s" "s"))
        (! ,letter)
        ($))))

(def pegs (seq [[name group a b] :in names] [name group (name-peg a b)]))

(defn- upper? [c] (<= (chr "A") c (chr "Z")))

(defn main [_ &opt dir]
  (def files (eebo/xml-files (or dir corpus)))
  (when (empty? files) (error "no XML files: run nu research/fetch-eebo-tcp1.nu first"))
  (def out @"id\tyear\ttitle\tname\tgroup\tjoin\tmatch\tbefore\tafter\n")
  (var in-range 0)
  (def counts @{})
  (eachp [n path] files
    (def raw (slurp path))
    (def {:title title :year year} (eebo/header raw))
    (when (and year (<= first-year year last-year))
      (++ in-range)
      (def body-start (or (first (peg/find-all ~(* "<TEXT" (set "> ")) raw)) 0))
      (def text (eebo/plain (string/slice raw body-start)))
      (def lower (string/ascii-lower text))
      (def id (first (string/split "." (last (string/split "/" path)))))
      (each [name group p] pegs
        (each i (peg/find-all p lower)
          (when (upper? (text i))
            (def [_ join _ end] (peg/match p lower i))
            (def k (+ 1 (get counts [id name] 0)))
            (put counts [id name] k)
            (buffer/push out
              (string/join
                (map |(string/replace-all "\t" " " $)
                     [(string id "-" name "-" k) (string year) (eebo/short-title title) name group join
                      (string/slice text i end)
                      (eebo/words-before text i context-words)
                      (eebo/words-after text end context-words)])
                "\t")
              "\n")))))
    (when (= 0 (mod (+ n 1) 2000))
      (eprint (+ n 1) "/" (length files) " files, " in-range " in range")))
  (spit out-path out)
  (print (length files) " files; " in-range " dated " first-year "-" last-year "; "
         (sum (values counts)) " matches -> " out-path))
