# Loading and validating the corpus: front.txt, sources.txt, arguments/*.txt.

(import ./text)
(import ./research)

(def statuses {"standing" true "retracted" true})

# How well an argument survives its refutation; defined in front.txt.
(def strengths ["strong" "moderate" "weak" "negligible"])

(defn arg-path [n] (string/format "arguments/%03d.txt" n))

(defn argument-files
  "Numbers of all argument files, ascending."
  []
  (sort (seq [f :in (os/dir "arguments")
              :let [m (peg/match ~(* (number :d+) ".txt" -1) f)]
              :when m]
          (first m))))

(defn- comma-list [s]
  (if (or (nil? s) (empty? (string/trim s)))
    @[]
    (map string/trim (string/split "," s))))

(defn parse-argument
  "Parse argument text. Returns a table; raises on malformed input."
  [text &opt n]
  (def [h body] (text/split-record text))
  (def num (scan-number (or (h :argument) "")))
  (unless num (error "missing or non-numeric Argument: header"))
  (when (and n (not= n num)) (errorf "file is numbered %d but says Argument: %d" n num))
  (each k [:title :category :status]
    (unless (h k) (errorf "argument %d: missing %s: header" num (string/ascii-upper (string k)))))
  (unless (statuses (h :status))
    (errorf "argument %d: Status must be standing or retracted, not %q" num (h :status)))
  (when (and (= "retracted" (h :status)) (not (h :retracted)))
    (errorf "argument %d: retracted arguments need a Retracted: header giving the reason" num))
  @{:n num
    :title (h :title)
    :category (h :category)
    :status (h :status)
    :strength (h :strength)
    :authors (h :authors)
    :retracted (h :retracted)
    :related (map scan-number (comma-list (h :related)))
    :advanced-by (comma-list (h :advanced-by))
    :sections (text/parse-sections body "Argument")})

(defn load-sources []
  (def by-key @{})
  (def order @[])
  (each r (text/parse-records (slurp "sources.txt"))
    (def k (r :key))
    (unless k (errorf "source without Key: %q" r))
    (when (by-key k) (errorf "duplicate source key %s" k))
    (each f [:short :author :title] (unless (r f) (errorf "source %s: missing %s" k f)))
    (put by-key k r)
    (array/push order k))
  {:by-key by-key :order order})

(defn- walk-inline
  "Call f on every inline token in an argument."
  [arg f]
  (def texts @[(arg :title) ;(if (arg :retracted) [(arg :retracted)] [])])
  (each [_ blocks] (arg :sections)
    (each [kind x] blocks
      (if (= kind :list) (array/concat texts x) (array/push texts x))))
  (each t texts (each tok (text/parse-inline t) (f tok))))

(defn cited-keys
  "Source keys cited by an argument, in order of first citation."
  [arg]
  (def seen @{})
  (def out @[])
  (defn see [k] (unless (seen k) (put seen k true) (array/push out k)))
  (each k (arg :advanced-by) (see k))
  (walk-inline arg (fn [[kind x]] (when (= kind :cite) (each [k] x (see k)))))
  out)

(defn load-corpus
  "Load and cross-check everything. `texts` optionally maps argument numbers
  to text to use instead of the file on disk."
  [&opt texts]
  (def sources (load-sources))
  (def [fh fbody] (text/split-record (slurp "front.txt")))
  (def args @{})
  (each n (argument-files)
    (put args n (parse-argument (or (get texts n) (slurp (arg-path n))) n)))
  (def problems @[])
  (def studies (research/load-studies))
  (eachp [id st] studies
    (def placed @{})
    (each [_ bs] (st :sections)
      (each [kind x] bs
        (when (= kind :figure)
          (put placed (x 0) true)
          (unless (get-in st [:figures (x 0)])
            (array/push problems (string/format "study %s: no figure %s in figures/" id (x 0)))))))
    (each name (keys (st :figures))
      (unless (placed name)
        (array/push problems (string/format "study %s: figure %s is not placed in STUDY.txt" id name)))))
  (eachp [n a] args
    (each r (a :related)
      (unless (args r) (array/push problems (string/format "argument %d: Related: %d does not exist" n r))))
    (each k (a :advanced-by)
      (unless ((sources :by-key) k) (array/push problems (string/format "argument %d: Advanced-By: unknown source %s" n k))))
    (each [_ bs] (a :sections)
      (each [kind x] bs
        (when (and (= kind :chart) (not (studies x)))
          (array/push problems (string/format "argument %d: chart of unknown study %s" n x)))
        (when (= kind :figure)
          (array/push problems (string/format "argument %d: figure %s outside a study" n (x 0))))))
    (unless (index-of (a :strength) strengths)
      (array/push problems (string/format "argument %d: Strength: must be one of %s" n (string/join strengths ", "))))
    (unless (find |(= "Refutation" (first $)) (a :sections))
      (array/push problems (string/format "argument %d: no == Refutation == section" n)))
    (walk-inline a
      (fn [[kind x]]
        (case kind
          :xref (unless (args x) (array/push problems (string/format "argument %d: reference to missing #%d" n x)))
          :cite (each [k] x
                  (unless ((sources :by-key) k)
                    (array/push problems (string/format "argument %d: unknown source [%s]" n k))))))))
  # Dangling references and unknown sources do not stop the site from
  # rendering (the preview shows them); `folio check` treats them as errors.
  # Related links are symmetric: show each in both directions.
  (def related @{})
  (eachp [n a] args
    (each r (a :related)
      (when (args r)
        (put-in related [n r] true)
        (put-in related [r n] true))))
  (eachp [n a] args
    (put a :all-related (sort (keys (get related n @{})))))
  (def categories @[])
  (each n (sort (keys args))
    (def c ((args n) :category))
    (unless (index-of c categories) (array/push categories c)))
  @{:problems (sort problems)
    :front {:header fh :sections (text/parse-sections fbody "Introduction")}
    :sources sources
    :studies studies
    :args args
    :numbers (sort (keys args))
    :categories categories})
