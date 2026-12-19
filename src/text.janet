# Parsing the plain-text formats.
#
# A record is a block of "Key: value" header lines (indented lines continue
# the previous value), then a blank line, then a free-text body. Bodies are
# split into sections by "== Name ==" lines, sections into blocks by blank
# lines. Inline markup is deliberately small:
#
#   _Some Title_          italics
#   [price2001, 112]      citation of sources.txt key, with optional locator;
#   [a1999; b2000, 4]     several citations separated by semicolons
#   #12                   cross-reference to argument 12

(defn parse-header
  "Parse header lines into a table keyed by lower-case keywords."
  [lines]
  (def h @{})
  (var k nil)
  (each line lines
    (if (and k (peg/match ~(set " \t") line))
      (put h k (string (h k) " " (string/trim line)))
      (if-let [[key val] (peg/match ~(* (<- (some (if-not (set ":\n") 1))) ":" (any " ") (<- (any 1))) line)]
        (do (set k (keyword (string/ascii-lower (string/trim key))))
            (put h k (string/trim val)))
        (errorf "malformed header line: %q" line))))
  h)

(defn split-record
  "Split text into [header-table body-text]."
  [text]
  (def lines (string/split "\n" text))
  (def blank (or (find-index empty? lines) (length lines)))
  [(parse-header (array/slice lines 0 blank))
   (string/join (array/slice lines (min (length lines) (+ blank 1))) "\n")])

(defn parse-records
  "Parse a file of header-only records separated by blank lines."
  [text]
  (def records @[])
  (var cur @[])
  (each line (array/push (string/split "\n" text) "")
    (cond
      (string/has-prefix? "#" line) nil # comment
      (empty? (string/trim line))
      (unless (empty? cur) (array/push records (parse-header cur)) (set cur @[]))
      (array/push cur line)))
  records)

(def- inline-grammar
  ~{:key (<- (* (some (range "az")) (4 (range "09")) (? (range "az"))))
    :loc (/ (<- (some (if-not (set ";]") 1))) ,string/trim)
    :one (group (* (any " ") :key (? (* "," :loc))))
    :cite (/ (* "[" (group (* :one (any (* ";" :one)))) "]") ,|[:cite $])
    :xref (/ (* "#" (number :d+) (not (range "az" "AZ"))) ,|[:xref $])
    :ital (/ (* (! (> -1 (range "az" "AZ" "09"))) "_" (<- (some (if-not (set "_\n") 1))) "_") ,|[:ital $])
    :text (/ (<- (some (if-not (set "[#_") 1))) ,|[:text $])
    :char (/ (<- 1) ,|[:text $])
    :main (* (any (+ :cite :xref :ital :text :char)) -1)})

(def- inline-peg (peg/compile inline-grammar))

(defn parse-inline
  "Tokenise inline markup: an array of [:text s] [:ital s] [:xref n]
  [:cite [[key loc] ...]]. Adjacent text tokens are merged."
  [s]
  (def out @[])
  (each tok (peg/match inline-peg s)
    (def prev (last out))
    (if (and prev (= :text (tok 0)) (= :text (prev 0)))
      (put out (- (length out) 1) [:text (string (prev 1) (tok 1))])
      (array/push out tok)))
  out)

(def- figure-line
  (peg/compile ~(* "figure:" (any " ") (<- (some (+ (range "az" "09") "-"))) (any " ")
                   (+ (* "|" (any " ") (<- (some 1))) (constant nil)) -1)))

(defn parse-blocks
  "Split a section into blocks: [:para text] [:quote text] [:list items]
  [:chart study-id] [:figure [name caption]]. A chart block is a single line
  \"chart: <study-id>\"; a figure block, allowed only in a study, is a single
  line \"figure: <name>\" or \"figure: <name> | <caption>\"."
  [text]
  (def blocks @[])
  (each chunk (string/split "\n\n" text)
    (def lines (filter |(not (empty? (string/trim $))) (string/split "\n" chunk)))
    (unless (empty? lines)
      (cond
        (and (= 1 (length lines)) (peg/match ~(* "chart:" (any " ") (some (+ (range "az" "09") "-")) -1) (first lines)))
        (array/push blocks [:chart (string/trim (string/slice (first lines) 6))])
        (and (= 1 (length lines)) (peg/match figure-line (first lines)))
        (array/push blocks [:figure (peg/match figure-line (first lines))])
        (all |(string/has-prefix? ">" $) lines)
        (array/push blocks [:quote (string/join (map |(string/trim (string/slice $ 1)) lines) " ")])
        (string/has-prefix? "- " (first lines))
        (let [items @[]]
          (each l lines
            (if (string/has-prefix? "- " l)
              (array/push items (string/slice l 2))
              (put items (- (length items) 1) (string (last items) " " (string/trim l)))))
          (array/push blocks [:list items]))
        (array/push blocks [:para (string/join (map string/trim lines) " ")]))))
  blocks)

(defn parse-sections
  "Split a body into sections: an array of [name blocks]. Text before the
  first heading belongs to the section named by `lead`."
  [body lead]
  (def sections @[])
  (var name lead)
  (var buf @[])
  (defn flush []
    (def blocks (parse-blocks (string/join buf "\n")))
    (unless (empty? blocks) (array/push sections [name blocks])))
  (each line (string/split "\n" body)
    (if-let [[h] (peg/match ~(* "==" (any " ") (<- (some (if-not "==" 1))) "==" (any " ") -1) line)]
      (do (flush) (set name (string/trim h)) (set buf @[]))
      (array/push buf line)))
  (flush)
  sections)
