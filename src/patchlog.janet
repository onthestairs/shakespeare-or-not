# The append-only edit history.
#
#   patches/NNN/SSSS.patch   one patch per recorded edit of argument NNN
#   patches/LEDGER           one line per patch, in recording order
#
# A patch is a header (Argument, Sequence, Date, Author, Summary, Result)
# followed by a GNU unified diff. Result is the SHA-256 of the argument file
# after applying it. Each LEDGER line is
#
#   <entry> <argument> <sequence> <sha256 of patch file> <chain>
#
# where chain = sha256("<previous chain> <entry> <argument> <sequence> <patch hash>")
# and the first previous chain is "genesis". Changing, removing or reordering
# any patch therefore breaks the chain from that point on. Comparing the
# ledger against a published copy (check.nu --against) catches a rewrite of
# the whole chain.

(import ./sha256 :prefix "")
(import ./diff)
(import ./text)
(import ./content)

(def ledger-path "patches/LEDGER")
(def genesis "genesis")

(def ledger-preamble
  ``# Folio patch ledger. Append-only: never edit existing lines.
# entry argument sequence patch-sha256 chain-sha256
# chain = sha256("<previous chain> <entry> <argument> <sequence> <patch-sha256>"), starting from "genesis"
``)

(def- ledger-preamble (string ledger-preamble "\n"))

(defn patch-path [n s] (string/format "patches/%03d/%04d.patch" n s))

(defn chain-hash [prev entry n s h]
  (sha256 (string/format "%s %d %d %d %s" prev entry n s h)))

(defn read-ledger
  "Parse the ledger. Returns an array of entries; raises on malformed lines."
  []
  (unless (os/stat ledger-path) (break @[]))
  (seq [line :in (string/split "\n" (slurp ledger-path))
        :unless (or (empty? line) (string/has-prefix? "#" line))]
    (def m (peg/match ~(* (number :d+) " " (number :d+) " " (number :d+) " "
                          (<- (64 :h)) " " (<- (64 :h)) -1) line))
    (unless m (errorf "malformed ledger line: %q" line))
    (def [entry n s h chain] m)
    {:entry entry :n n :seq s :hash h :chain chain}))

(defn read-patch [path]
  (def raw (slurp path))
  (def [header diff-text] (text/split-record (string raw)))
  {:path path :raw raw :header header :diff diff-text
   :hash (sha256 raw)})

(defn verify
  "Check the whole history. Returns a table:
    :errors      integrity failures (history altered, missing, inconsistent)
    :unrecorded  argument numbers whose file differs from its replayed history
    :revisions   n -> array of {:seq :patch :text}, for rendering history"
  []
  (def errors @[])
  (def revisions @{})
  (defn fail [& xs] (array/push errors (string ;xs)))
  (def ledger (try (read-ledger) ([e] (fail e) @[])))
  # 1. The chain itself.
  (var prev genesis)
  (eachp [i e] ledger
    (when (not= (e :entry) (+ i 1))
      (fail "ledger entry " (+ i 1) " is numbered " (e :entry)))
    (def want (chain-hash prev (e :entry) (e :n) (e :seq) (e :hash)))
    (when (not= want (e :chain))
      (fail "ledger chain broken at entry " (e :entry)))
    (set prev (e :chain)))
  # 2. Ledger and patch files correspond one-to-one, sequences contiguous.
  (def by-arg @{})
  (each e ledger
    (unless (by-arg (e :n)) (put by-arg (e :n) @[]))
    (def xs (by-arg (e :n)))
    (when (not= (e :seq) (+ 1 (length xs)))
      (fail "ledger entry " (e :entry) ": argument " (e :n) " sequence " (e :seq)
            " out of order (expected " (+ 1 (length xs)) ")"))
    (array/push xs e))
  (when (os/stat "patches")
    (each d (os/dir "patches")
      (when (= :directory (os/stat (string "patches/" d) :mode))
        (def n (scan-number d))
        (each f (os/dir (string "patches/" d))
          (def s (first (or (peg/match ~(* (number :d+) ".patch" -1) f) [nil])))
          (unless (and n s (find |(= s ($ :seq)) (get by-arg n [])))
            (fail "patches/" d "/" f " is not in the ledger"))))))
  # 3. Replay every argument and compare with the file on disk.
  (def unrecorded @[])
  (def on-disk (content/argument-files))
  (each n on-disk
    (unless (by-arg n)
      (array/push unrecorded n)))
  (eachp [n entries] by-arg
    (def revs @[])
    (var lines @[])
    (var ok true)
    (each e entries
      (def path (patch-path n (e :seq)))
      (if-not (os/stat path)
        (do (fail path " is missing") (set ok false))
        (let [p (read-patch path)]
          (when (not= (p :hash) (e :hash))
            (fail path " has been altered since it was recorded (ledger entry " (e :entry) ")")
            (set ok false))
          (when ok
            (try
              (do
                (set lines (diff/apply-hunks lines (p :diff)))
                (def t (diff/join-lines lines))
                (when (not= (string "sha256:" (sha256 t)) (get-in p [:header :result]))
                  (fail path ": replay does not produce its recorded Result hash")
                  (set ok false))
                (array/push revs {:seq (e :seq) :patch p :text t}))
              ([err] (fail path ": " err) (set ok false)))))))
    (put revisions n revs)
    (cond
      (not (index-of n on-disk))
      (fail (content/arg-path n) " has recorded history but has been deleted; "
            "arguments are retracted, never removed")
      (and ok (not= (string (slurp (content/arg-path n))) (get (last revs) :text)))
      (array/push unrecorded n)))
  @{:errors errors :unrecorded (sort unrecorded) :revisions revisions :ledger ledger})

(defn- now-utc []
  (def d (os/date))
  (string/format "%04d-%02d-%02dT%02d:%02d:%02dZ"
                 (d :year) (+ 1 (d :month)) (+ 1 (d :month-day))
                 (d :hours) (d :minutes) (d :seconds)))

(defn record
  "Record the current state of argument n as a new patch. Returns the patch path."
  [n summary author]
  (when (or (empty? (string/trim summary)) (string/find "\n" summary))
    (error "the summary must be a single non-empty line"))
  (def state (verify))
  (unless (empty? (state :errors))
    (error (string "history is inconsistent; refusing to record:\n  "
                   (string/join (state :errors) "\n  "))))
  (def path (content/arg-path n))
  (unless (os/stat path) (errorf "%s does not exist" path))
  # Normalise line endings and the final newline so that the file on disk is
  # byte-identical to the replayed history.
  (var current (string/replace-all "\r\n" "\n" (slurp path)))
  (unless (or (empty? current) (string/has-suffix? "\n" current))
    (set current (string current "\n")))
  (content/parse-argument current n) # refuse to record a malformed argument
  (spit path current)
  (def revs (get-in state [:revisions n] []))
  (def before (if (empty? revs) "" ((last revs) :text)))
  (when (= before current) (errorf "argument %d has no unrecorded changes" n))
  (def s (+ 1 (length revs)))
  (def rel path)
  (def patch
    (string
      "Folio-Patch: 1\n"
      "Argument: " n "\n"
      "Sequence: " s "\n"
      "Date: " (now-utc) "\n"
      "Author: " author "\n"
      "Summary: " summary "\n"
      "Result: sha256:" (sha256 current) "\n"
      "\n"
      (if (empty? revs) "--- /dev/null\n" (string "--- a/" rel "\n"))
      "+++ b/" rel "\n"
      (diff/hunks (diff/split-lines before) (diff/split-lines current))))
  (os/mkdir "patches")
  (os/mkdir (string/format "patches/%03d" n))
  (def ppath (patch-path n s))
  (spit ppath patch)
  (def ledger (state :ledger))
  (def entry (+ 1 (length ledger)))
  (def prev (if (empty? ledger) genesis ((last ledger) :chain)))
  (def h (sha256 patch))
  (unless (os/stat ledger-path) (spit ledger-path ledger-preamble))
  (spit ledger-path
        (string/format "%d %d %d %s %s\n" entry n s h (chain-hash prev entry n s h))
        :a)
  ppath)
