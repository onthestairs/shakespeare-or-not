# Write the data for the study page's figures. Added after the result was
# reported; the breakdowns by decade and by text were not registered.
#
# Writes, in figures/:
#   decades.bars.csv  the share of kept occurrences of "Shakespeare" printed
#                     with a hyphen, by decade of printing
#   books.bars.csv    the books that print "Shakespeare" with a hyphen at
#                     least once, and how many times they do
#   texts.bars.csv    for each group, the share of texts that use a hyphen
#                     at least once, counting a text once for each name
#
#   janet research/hyphenation/figures.janet   (from the project root)

(import ../ever-living/summarise :as ev)

(def dir "research/hyphenation")
(def groups [["shakespeare" "Shakespeare"] ["real" "Real surnames"] ["pseudonym" "Pseudonyms"]])

# Short titles for the books that print the name with a hyphen, by text.
(def short-titles
  {"A15606" "Wits Recreations"
   "A11954" "The First Folio"
   "A12043" "Sonnets (one issue)"
   "A12044" "Sonnets (another issue)"
   "A03207" "Heywood: Hierarchy of the Angels"
   "A11978" "King Lear"
   "A12034" "Poems"
   "A04632" "Jonson: Works"
   "A15487" "Willobie his Avisa"
   "A18592" "Stow and Howes: Annals"
   "A14875" "Webster: The White Devil"
   "A11988" "The Merry Wives of Windsor"
   "A11612" "Scoloker: Daiphantus"
   "A17848" "Camden: Remains"})

(defn- spit-csv [name header rows]
  (spit (string dir "/figures/" name)
        (string header "\n" (string/join (map |(string/join (map string $) ",") rows) "\n") "\n")))

(defn- text-of [m] (first (string/split "-" (m :id))))

(defn main [& _]
  (def checks (tabseq [r :in (ev/read-tsv (string dir "/checks.tsv"))] (r :id) r))
  (def kept (filter |(and (= "yes" (get-in checks [($ :id) :kept]))
                          (index-of ($ :join) ["hyphen" "solid"]))
                    (ev/read-tsv (string dir "/matches.tsv"))))
  (def shakespeare (filter |(= "shakespeare" ($ :group)) kept))
  (os/mkdir (string dir "/figures"))

  # By decade.
  (def decades @{})
  (each m shakespeare
    (def d (* 10 (math/floor (/ (scan-number (m :year)) 10))))
    (def [h n] (get decades d [0 0]))
    (put decades d [(+ h (if (= "hyphen" (m :join)) 1 0)) (+ n 1)]))
  (spit-csv "decades.bars.csv" "label,percent hyphenated"
            (seq [d :in (sorted (keys decades)) :let [[h n] (decades d)]]
              [(string/format "%ds (%d of %d)" d h n) (string/format "%.0f" (* 100 (/ h n)))]))

  # By book.
  (def books @{})
  (each m shakespeare
    (def t (text-of m))
    (unless (books t) (put books t @{:h 0 :n 0 :year (m :year)}))
    (put (books t) :n (+ 1 ((books t) :n)))
    (when (= "hyphen" (m :join)) (put (books t) :h (+ 1 ((books t) :h)))))
  (def with-h (filter |(> ((books $) :h) 0) (keys books)))
  (spit-csv "books.bars.csv" "label,occurrences with a hyphen"
            (seq [t :in (sort-by |[(- ((books $) :h)) ((books $) :year) $] with-h)
                  :let [b (books t)]]
              (def title (or (short-titles t) (errorf "no short title for %s" t)))
              [(string/format "%s %s (%d of %d)" title (b :year) (b :h) (b :n)) (b :h)]))

  # Texts using a hyphen at least once, counted for each name and summed
  # over the group's names, as summarise.janet counts them.
  (spit-csv "texts.bars.csv" "label,percent of texts"
            (seq [[g label] :in groups]
              (def texts @{})
              (each m (filter |(= g ($ :group)) kept)
                (def t [(m :name) (text-of m)])
                (put texts t (or (texts t) (= "hyphen" (m :join)))))
              (def k (count identity (values texts)))
              [(string/format "%s (%d of %d texts)" label k (length texts))
               (string/format "%.0f" (* 100 (/ k (length texts))))]))
  (print "wrote " dir "/figures"))
