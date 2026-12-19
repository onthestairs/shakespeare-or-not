# The same corpus as a Typst book.

(import ./text)
(import ./content)
(import ./render)

(defn- push
  "buffer/push, but numbers are written as decimal text, not as bytes."
  [b & xs]
  (each x xs (buffer/push b (if (number? x) (string x) x)))
  b)

(defn esc
  "Escape text for Typst markup."
  [s]
  (def out @"")
  (each c (string s)
    (if (index-of c (string/bytes "\\/#*_`$<>@[]~=+"))
      (push out "\\" (string/from-bytes c))
      (buffer/push-byte out c)))
  # A paragraph opening "- " or "12. " would become a list.
  (def s (string out))
  (if-let [[digits] (peg/match ~(* (<- :d+) ".") s)]
    (string digits "\\" (string/slice s (length digits)))
    (if (string/has-prefix? "-" s) (string "\\" s) s)))

(defn inline [corpus s]
  (def out @"")
  (each [kind x] (text/parse-inline s)
    (case kind
      :text (push out (esc x))
      :ital (push out "_" (esc x) "_")
      :xref (push out "#link(<arg-" x ">)[§" x "]")
      :cite (do
              (push out "(")
              (eachp [i c] x
                (when (> i 0) (push out "\\; "))
                (push out "#link(<src-" (c 0) ">)[" (esc (render/cite-text (corpus :sources) c)) "]"))
              (push out ")"))))
  # Inline text is joined into one line, so only its start can trigger list syntax.
  (string out))

(defn blocks [corpus bs]
  (def out @"")
  (each [kind x] bs
    (case kind
      :para (push out (inline corpus x) "\n\n")
      :quote (push out "#quote(block: true)[" (inline corpus x) "]\n\n")
      :chart (let [st (get-in corpus [:studies x])]
               (if (get st :chart)
                 (push out "#figure(image(\"charts/" x ".svg\", width: 100%), caption: [Original research: "
                       (esc (get-in st [:header :title] x)) ", registered " (esc (get-in st [:header :registered] "")) ".])\n\n")
                 (push out "#text(size: 8.5pt)[\\[Chart pending: " (esc (get-in st [:header :title] x)) "\\]]\n\n")))
      :list (do (each i x (push out "- " (inline corpus i) "\n"))
                (push out "\n"))))
  (string out))

(defn- reference [corpus s]
  (string (esc (s :author)) (if (string/has-suffix? "." (s :author)) " " ". ")
          (if (s :in)
            (string "“" (inline corpus (s :title)) ".” In _" (inline corpus (s :in)) "_. ")
            (string "_" (inline corpus (s :title)) "_. "))
          (if (s :published) (string (inline corpus (s :published)) ". ") "")
          (if (s :note) (string (inline corpus (s :note)) " ") "")
          (if (s :url) (string "#link(\"" (s :url) "\")") "")))

(defn typst-source [corpus state]
  (def fh (get-in corpus [:front :header]))
  (def out @"")
  (def ledger (state :ledger))
  (push out
    "#set document(title: \"" (string/replace-all "\"" "\\\"" (fh :title)) "\")\n"
    "#set page(paper: \"a5\", margin: (x: 18mm, y: 20mm), numbering: \"1\")\n"
    "#set text(size: 10pt, lang: \"en\")\n"
    "#set par(justify: true)\n"
    "#show heading.where(level: 1): it => { pagebreak(weak: true); v(2em); it; v(1em) }\n"
    "#show heading.where(level: 3): set text(size: 10pt, style: \"italic\", weight: \"regular\")\n\n"
    "#page(numbering: none)[#align(center + horizon)[\n"
    "#text(size: 18pt, weight: \"bold\")[" (inline corpus (fh :title)) "]\n\n"
    (if (fh :subtitle) (string "#emph[" (inline corpus (fh :subtitle)) "]\n\n") "")
    "#v(3em)\n#text(size: 8pt)[Ledger head " (if (empty? ledger) "(empty)" (string/slice ((last ledger) :chain) 0 16))
    ", " (length ledger) " entries]\n]]\n\n"
    "#outline(depth: 1)\n\n")
  (each [name bs] (get-in corpus [:front :sections])
    (push out "= " (esc name) "\n\n" (blocks corpus bs)))
  (eachp [ci c] (corpus :categories)
    (push out "= " (render/roman ci) ". " (esc c) "\n\n")
    (each n (corpus :numbers)
      (def a (get-in corpus [:args n]))
      (when (= c (a :category))
        (push out "== §" n ". " (inline corpus (a :title)) " <arg-" n ">\n\n")
        (when (= "retracted" (a :status))
          (push out "#block(stroke: 1pt, inset: 6pt, width: 100%)[*Retracted.* "
                       (inline corpus (a :retracted)) "]\n\n"))
        (when (a :authors)
          (push out "#text(size: 8.5pt)[Written by: " (esc (a :authors)) "]\n\n"))
        (when (a :strength)
          (push out "#text(size: 8.5pt)[Strength: " (esc (a :strength)) "]\n\n"))
        (unless (empty? (a :advanced-by))
          (push out "#text(size: 8.5pt)[Advanced by: "
                       (string/join (map |(string "#link(<src-" $ ">)[" (esc (render/cite-text (corpus :sources) [$])) "]")
                                         (a :advanced-by)) "\\; ")
                       "]\n\n"))
        (each [name bs] (a :sections)
          (push out "=== " (esc (if (= name "Argument") "The Argument" name)) "\n\n" (blocks corpus bs)))
        (unless (empty? (a :all-related))
          (push out "#text(size: 8.5pt)[Related: "
                       (string/join (map |(string "#link(<arg-" $ ">)[§" $ "]") (a :all-related)) ", ")
                       "]\n\n")))))
  (push out "= Sources\n\n#set par(hanging-indent: 1.5em, justify: false)\n\n")
  (each k (sort-by |(string/ascii-lower (get-in corpus [:sources :by-key $ :short])) (get-in corpus [:sources :order]))
    (def s (get-in corpus [:sources :by-key k]))
    (push out "*" (esc (s :short)) "*. " (reference corpus s) " #metadata(none) <src-" k ">\n\n"))
  (string out))
