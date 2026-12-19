# Line diffs in GNU unified format, and a strict (fuzz-free) applier.
#
# Hunk headers follow GNU conventions so that the patches in patches/ can be
# replayed by `patch` as well as by this module; check.nu relies on that.

(def context 3)

(defn split-lines
  "Split text into lines. A trailing newline does not produce an empty line."
  [text]
  (def lines (string/split "\n" text))
  (when (= "" (last lines)) (array/pop lines))
  lines)

(defn join-lines [lines]
  (if (empty? lines) "" (string (string/join lines "\n") "\n")))

(defn edit-script
  "Longest-common-subsequence edit script: an array of [op line], op one of
  :eq :del :add."
  [a b]
  (def n (length a))
  (def m (length b))
  # lcs[i][j] = LCS length of a[i..] and b[j..]
  (def lcs (seq [_ :range [0 (+ n 1)]] (array/new-filled (+ m 1) 0)))
  (loop [i :down-to [(- n 1) 0]
         j :down-to [(- m 1) 0]]
    (put (lcs i) j
         (if (= (a i) (b j))
           (+ 1 ((lcs (+ i 1)) (+ j 1)))
           (max ((lcs (+ i 1)) j) ((lcs i) (+ j 1))))))
  (def ops @[])
  (var i 0)
  (var j 0)
  (while (or (< i n) (< j m))
    (cond
      (and (< i n) (< j m) (= (a i) (b j)))
      (do (array/push ops [:eq (a i)]) (++ i) (++ j))
      (and (< i n) (or (= j m) (>= ((lcs (+ i 1)) j) ((lcs i) (+ j 1)))))
      (do (array/push ops [:del (a i)]) (++ i))
      (do (array/push ops [:add (b j)]) (++ j))))
  ops)

(defn- range-spec [start len]
  # GNU: an empty range names the line *before* the change.
  (string/format "%d,%d" (if (= len 0) (- start 1) start) len))

(defn hunks
  "Unified-diff hunks (as a string) turning lines a into lines b."
  [a b]
  (def ops (edit-script a b))
  (def changed (seq [k :range [0 (length ops)] :unless (= :eq (first (ops k)))] k))
  (when (empty? changed) (break ""))
  # Group changes whose separating run of equal lines is short.
  (def groups @[])
  (each k changed
    (def g (last groups))
    (if (and g (<= (- k (last g)) (+ 1 (* 2 context))))
      (array/push g k)
      (array/push groups @[k])))
  (def out @"")
  (each g groups
    (def from (max 0 (- (first g) context)))
    (def to (min (length ops) (+ (last g) context 1)))
    (var old-start 1)
    (var new-start 1)
    (for k 0 from
      (case (first (ops k))
        :eq (do (++ old-start) (++ new-start))
        :del (++ old-start)
        :add (++ new-start)))
    (var old-len 0)
    (var new-len 0)
    (def body @"")
    (for k from to
      (def [op line] (ops k))
      (case op
        :eq (do (++ old-len) (++ new-len) (buffer/push body " " line "\n"))
        :del (do (++ old-len) (buffer/push body "-" line "\n"))
        :add (do (++ new-len) (buffer/push body "+" line "\n"))))
    (buffer/push out "@@ -" (range-spec old-start old-len)
                 " +" (range-spec new-start new-len) " @@\n" body))
  (string out))

(defn parse-hunks
  "Parse the hunks of a unified diff into structs."
  [text]
  (def hs @[])
  (each line (split-lines text)
    (cond
      (string/has-prefix? "@@ " line)
      (let [m (peg/match ~(* "@@ -" (number :d+) (? (* "," (number :d+)))
                             " +" (number :d+) (? (* "," (number :d+))) " @@")
                         line)]
        (unless m (errorf "bad hunk header: %s" line))
        (def [os ol ns nl] (if (= 4 (length m)) m [(m 0) 1 (m 1) 1]))
        (array/push hs @{:old-start os :old-len ol :new-start ns :new-len nl :lines @[]}))
      (or (string/has-prefix? "---" line) (string/has-prefix? "+++" line))
      nil
      (and (last hs) (not (empty? line)) (index-of (line 0) [(chr " ") (chr "-") (chr "+")]))
      (array/push ((last hs) :lines) [(case (line 0) (chr " ") :eq (chr "-") :del :add)
                                      (string/slice line 1)])))
  hs)

(defn apply-hunks
  "Apply a unified diff to lines, strictly: every context and deleted line must
  match exactly where the header says. Returns the new lines."
  [lines diff-text]
  (def out @[])
  (var pos 0) # index into lines of the next unconsumed line
  (each h (parse-hunks diff-text)
    (def start (if (= 0 (h :old-len)) (h :old-start) (- (h :old-start) 1)))
    (when (< start pos) (errorf "hunk at line %d overlaps previous hunk" (h :old-start)))
    (while (< pos start)
      (when (>= pos (length lines)) (errorf "hunk at line %d is past end of file" (h :old-start)))
      (array/push out (lines pos))
      (++ pos))
    (each [op text] (h :lines)
      (case op
        :add (array/push out text)
        (do
          (unless (= text (get lines pos))
            (errorf "patch does not apply at line %d: expected %q, found %q"
                    (+ pos 1) text (get lines pos)))
          (when (= op :eq) (array/push out text))
          (++ pos)))))
  (while (< pos (length lines))
    (array/push out (lines pos))
    (++ pos))
  out)
