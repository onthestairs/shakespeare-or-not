# Find every section tagged as a dedication (TYPE containing "dedicat") in
# EEBO-TCP Phase I texts dated 1585-1615, and flag those whose first sixty
# words contain a title of the peerage (for texts of 1585-1605) or the name
# Southampton. Writes candidates.tsv with the full text of each flagged one.
#
#   janet research/dedications/extract.janet   (from the project root)

(import ../ever-living/extract :as eebo)

(def corpus "corpora/eebo-tcp1")
(def dir "research/dedications")
(def first-year 1585)
(def last-peer-year 1605)
(def last-year 1615)
(def opening 60)

(defn- normalise
  "Lower case, u for v, i for j and y, letters only."
  [w]
  (def out @"")
  (each c (string/ascii-lower w)
    (cond
      (= c (chr "v")) (buffer/push out "u")
      (or (= c (chr "j")) (= c (chr "y"))) (buffer/push out "i")
      (<= (chr "a") c (chr "z")) (buffer/push-byte out c)))
  (string out))

# Normalised forms of the titles of the peerage.
(def- peer-words
  (tabseq [w :in ["earl" "earle" "earles" "earls" "erle" "erles"
                  "countes" "countess" "countesse" "countesses"
                  "baron" "barons" "barone" "barones" "baroness" "baronesse"
                  "duke" "dukes" "duches" "duchess" "duchesse" "dutches" "dutchess" "dutchesse"]]
    w true))
(def- peer-prefixes ["uicount" "uiscount" "marques" "marquis" "marchion"])

(defn- peer-word? [w]
  (or (peer-words w) (some |(string/has-prefix? $ w) peer-prefixes)))

(defn- southampton? [w]
  (some |(string/find $ w) ["southampton" "southhampton" "southamton"]))

# <DIVn TYPE="...dedicat..."> and its closing </DIVn>.
(def- dedication-open
  (peg/compile ~(any (+ (* (/ (position) ,identity) "<DIV" (<- (range "19")) (any (if-not (+ ">" "TYPE=") 1)) "TYPE=\"" (<- (to "\"")) (thru ">") (/ (position) ,identity))
                        1))))

(defn- dedications [raw]
  (def found (peg/match dedication-open raw))
  (seq [[start level type body] :in (partition 4 found)
        :when (string/find "dedicat" (string/ascii-lower type))]
    (def end (or (string/find (string "</DIV" level ">") raw body) (length raw)))
    [type (eebo/plain (string/slice raw body end))]))

(defn main [_ &opt corpus-dir]
  (def files (eebo/xml-files (or corpus-dir corpus)))
  (def out @"id\tyear\ttitle\ttype\tpeer\tsouthampton\twords\ttext\n")
  (var in-range 0) (var tagged 0) (var peers 0) (var southamptons 0)
  (eachp [n path] files
    (def raw (slurp path))
    (def {:title title :year year} (eebo/header raw))
    (when (and year (<= first-year year last-year))
      (++ in-range)
      (def id (first (string/split "." (last (string/split "/" path)))))
      (eachp [k [type text]] (dedications raw)
        (++ tagged)
        (def words (string/split " " text))
        (def head (map normalise (array/slice words 0 (min opening (length words)))))
        (def peer (and (<= year last-peer-year) (truthy? (some peer-word? head))))
        (def south (truthy? (some southampton? head)))
        (when peer (++ peers))
        (when south (++ southamptons))
        (when (or peer south)
          (buffer/push out
            (string/join
              (map |(string/replace-all "\t" " " $)
                   [(string id "-" (+ k 1)) (string year) (eebo/short-title title) type
                    (if peer "yes" "no") (if south "yes" "no") (string (length words)) text])
              "\t")
            "\n"))))
    (when (= 0 (mod (+ n 1) 5000))
      (eprint (+ n 1) "/" (length files) " files, " in-range " in range")))
  (spit (string dir "/candidates.tsv") out)
  (print (length files) " files; " in-range " dated " first-year "-" last-year "; "
         tagged " dedications; " peers " to peers (to " last-peer-year "), "
         southamptons " naming Southampton -> " dir "/candidates.tsv"))
