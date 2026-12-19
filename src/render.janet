# HTML rendering. Produces a table of output path -> page text.

(import ./text)
(import ./content)
(import ./research)

(defn- push
  "buffer/push, but numbers are written as decimal text, not as bytes."
  [b & xs]
  (each x xs (buffer/push b (if (number? x) (string x) x)))
  b)

(defn esc [s]
  (->> (string s)
       (string/replace-all "&" "&amp;")
       (string/replace-all "<" "&lt;")
       (string/replace-all ">" "&gt;")
       (string/replace-all "\"" "&quot;")))

(def roman ["I" "II" "III" "IV" "V" "VI" "VII" "VIII" "IX" "X" "XI" "XII" "XIII" "XIV" "XV"])

(defn arg-href [n] (string n ".html"))

(defn cite-text
  "Author-date text for one citation, e.g. Chambers 1930, 2:169."
  [sources [k loc]]
  (def s (get-in sources [:by-key k]))
  (string (if s (s :short) k) (if loc (string ", " loc) "")))

(defn inline
  "Render inline markup to HTML."
  [corpus s]
  (def out @"")
  (each [kind x] (text/parse-inline s)
    (case kind
      :text (push out (esc x))
      :ital (push out "<i>" (esc x) "</i>")
      :xref (if-let [a (get-in corpus [:args x])]
              (push out "<a href=\"" (arg-href x) "\" title=\"" (esc (a :title)) "\">&sect;" x "</a>")
              (push out "<span class=\"missing\" title=\"not yet written\">&sect;" x "</span>"))
      :cite (do
              (push out "(")
              (eachp [i c] x
                (when (> i 0) (push out "; "))
                (push out "<a class=\"cite\" href=\"sources.html#" (esc (c 0)) "\">"
                             (esc (cite-text (corpus :sources) c)) "</a>"))
              (push out ")"))))
  (string out))

(defn blocks
  "Render blocks to HTML; st is the study whose page they are on, if any."
  [corpus bs &opt st]
  (def out @"")
  (each [kind x] bs
    (case kind
      :para (push out "<p>" (inline corpus x) "</p>\n")
      :quote (push out "<blockquote><p>" (inline corpus x) "</p></blockquote>\n")
      :chart (let [st (get-in corpus [:studies x])
                   h (get st :header {})
                   link (string "<a href=\"study-" x ".html\">" (esc (or (h :title) x)) "</a>")]
               (if (get st :chart)
                 (push out "<figure class=\"chart\">\n" (research/svg (st :chart) (h :chart-title))
                       "<figcaption>Original research: " link ", registered " (esc (h :registered)) ".</figcaption>\n</figure>\n")
                 (push out "<p class=\"meta\">[Chart pending: " link " has not yet reported.]</p>\n")))
      :figure (let [[name caption] x
                    fig (get-in st [:figures name])]
                (if fig
                  (push out "<figure class=\"chart\">\n" (research/figure-svg fig)
                        (if caption (string "<figcaption>" (inline corpus caption) "</figcaption>\n") "")
                        "</figure>\n")
                  (push out "<p class=\"meta\">[Missing figure: " (esc name) "]</p>\n")))
      :list (do (push out "<ul>\n")
                (each i x (push out "<li>" (inline corpus i) "</li>\n"))
                (push out "</ul>\n"))))
  (string out))

(defn reference
  "Full bibliographic entry for a source."
  [corpus s]
  (string (esc (s :author)) (if (string/has-suffix? "." (s :author)) " " ". ")
          (if (s :in)
            (string "&ldquo;" (inline corpus (s :title)) ".&rdquo; In <i>" (inline corpus (s :in)) "</i>. ")
            (string "<i>" (inline corpus (s :title)) "</i>. "))
          (if (s :published) (string (inline corpus (s :published)) ". ") "")
          (if (s :note) (string (inline corpus (s :note)) " ") "")
          (if (s :url) (string "&lt;<a href=\"" (esc (s :url)) "\">" (esc (s :url)) "</a>&gt;") "")))

(defn page [corpus state title body &opt dev]
  (def ledger (state :ledger))
  (def head (if (empty? ledger) "(empty)" (string/slice ((last ledger) :chain) 0 16)))
  (string
    "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
    "<title>" (esc title) "</title>\n"
    "<link rel=\"stylesheet\" href=\"style.css\">\n</head>\n<body>\n"
    "<p class=\"nav\">[ <a href=\"index.html\">Contents</a> | <a href=\"sources.html\">Sources</a> | "
    "<a href=\"research.html\">Research</a> | <a href=\"changes.html\">Recent changes</a> ]</p>\n<hr>\n"
    body
    "<hr>\n<address>"
    (esc (get-in corpus [:front :header :title] "")) ". "
    "Ledger: " (length ledger) " entries, head <code>" head "</code>.</address>\n"
    (if dev
      (string "<script>(function(){var v=\"" dev "\";setInterval(function(){"
              "fetch('/__version').then(function(r){return r.text()}).then(function(t){if(t!==v)location.reload()})"
              ".catch(function(){})},500)})()</script>\n")
      "")
    "</body>\n</html>\n"))

(defn- status-mark [a]
  (if (= "retracted" (a :status)) " <span class=\"retracted\">[retracted]</span>" ""))

(defn- argument-body
  "The body of an argument page, shared by current and historical revisions."
  [corpus a]
  (def out @"")
  (def ci (index-of (a :category) (corpus :categories)))
  (push out "<p class=\"crumbs\"><a href=\"index.html\">Contents</a> &rsaquo; "
               (if ci (string (roman ci) ". ") "") (esc (a :category)) "</p>\n")
  (push out "<h1>&sect;" (a :n) ". " (inline corpus (a :title)) "</h1>\n")
  (when (= "retracted" (a :status))
    (push out "<div class=\"banner\"><p><b>Retracted.</b> " (inline corpus (a :retracted)) "</p></div>\n"))
  (when (a :authors)
    (push out "<p class=\"meta\">Written by: " (esc (a :authors)) "</p>\n"))
  (when (a :strength)
    (push out "<p class=\"meta\">Strength: <a class=\"strength\" href=\"index.html#strength\">"
          (esc (a :strength)) "</a></p>\n"))
  (unless (empty? (a :advanced-by))
    (push out "<p class=\"meta\">Advanced by: "
                 (string/join (map |(string "<a href=\"sources.html#" (esc $) "\">"
                                            (esc (cite-text (corpus :sources) [$])) "</a>")
                                   (a :advanced-by)) "; ")
                 "</p>\n"))
  (each [name bs] (a :sections)
    (push out "<h2>" (esc (if (= name "Argument") "The Argument" name)) "</h2>\n" (blocks corpus bs)))
  (def rel (or (a :all-related) (a :related)))
  (unless (empty? rel)
    (push out "<h2>Related Arguments</h2>\n<ul>\n")
    (each r rel
      (when-let [b (get-in corpus [:args r])]
        (push out "<li><a href=\"" (arg-href r) "\">&sect;" r ". " (inline corpus (b :title)) "</a>"
                     (status-mark b) "</li>\n")))
    (push out "</ul>\n"))
  (def keys (filter |(get-in corpus [:sources :by-key $]) (content/cited-keys a)))
  (unless (empty? keys)
    (push out "<h2>Works Cited</h2>\n<ul class=\"refs\">\n")
    (each k (sort-by |(get-in corpus [:sources :by-key $ :short]) keys)
      (push out "<li>" (reference corpus (get-in corpus [:sources :by-key k])) "</li>\n"))
    (push out "</ul>\n"))
  (string out))

(defn argument-page [corpus state n dev]
  (def a (get-in corpus [:args n]))
  (def revs (get-in state [:revisions n] []))
  (def nums (corpus :numbers))
  (def i (index-of n nums))
  (def prev (if (> i 0) (nums (- i 1))))
  (def next (get nums (+ i 1)))
  (def unrecorded (index-of n (state :unrecorded)))
  (page corpus state (string "§" n ". " (a :title))
        (string
          (argument-body corpus a)
          "<hr>\n<p class=\"meta\">"
          (if prev (string "&larr; <a href=\"" (arg-href prev) "\">&sect;" prev "</a> | ") "")
          "<a href=\"" n ".history.html\">History</a> (" (length revs) " revision"
          (if (= 1 (length revs)) "" "s") ")"
          (if unrecorded " <b>&middot; this page has unrecorded edits</b>" "")
          (if next (string " | <a href=\"" (arg-href next) "\">&sect;" next "</a> &rarr;") "")
          "</p>\n")
        dev))

(defn- diff-html [diff-text]
  (def out @"<pre class=\"diff\">")
  (each line (string/split "\n" diff-text)
    (cond
      (string/has-prefix? "@@" line) (push out "<span class=\"hunk\">" (esc line) "</span>\n")
      (string/has-prefix? "+++" line) nil
      (string/has-prefix? "---" line) nil
      (string/has-prefix? "+" line) (push out "<ins>" (esc line) "</ins>\n")
      (string/has-prefix? "-" line) (push out "<del>" (esc line) "</del>\n")
      (empty? line) nil
      (push out (esc line) "\n")))
  (push out "</pre>\n")
  (string out))

(defn history-page [corpus state n dev]
  (def a (get-in corpus [:args n]))
  (def revs (get-in state [:revisions n] []))
  (def out @"")
  (push out "<p class=\"crumbs\"><a href=\"index.html\">Contents</a> &rsaquo; "
               "<a href=\"" (arg-href n) "\">&sect;" n "</a> &rsaquo; History</p>\n"
               "<h1>History of &sect;" n ". " (inline corpus (a :title)) "</h1>\n"
               "<p>Every recorded edit to this argument, oldest first. Each revision is a patch "
               "kept in <code>patches/" (string/format "%03d" n) "/</code>; the patches are "
               "chained by hash in the ledger, so the history cannot be altered.</p>\n")
  (when (index-of n (state :unrecorded))
    (push out "<div class=\"banner\"><p>The current text has edits that have not yet been recorded.</p></div>\n"))
  (each r (reverse revs)
    (def h (get-in r [:patch :header]))
    (push out "<h2 id=\"r" (r :seq) "\">Revision " (r :seq) "</h2>\n"
                 "<table class=\"rev\">\n"
                 "<tr><th>Date</th><td>" (esc (h :date)) "</td></tr>\n"
                 "<tr><th>Author</th><td>" (esc (h :author)) "</td></tr>\n"
                 "<tr><th>Summary</th><td>" (esc (h :summary)) "</td></tr>\n"
                 "<tr><th>Patch</th><td><code>" (esc (get-in r [:patch :path])) "</code> "
                 "(sha256 <code>" (string/slice (get-in r [:patch :hash]) 0 16) "</code>)</td></tr>\n"
                 "<tr><th>Text</th><td><a href=\"" n ".r" (r :seq) ".html\">view this revision</a></td></tr>\n"
                 "</table>\n"
                 (diff-html (get-in r [:patch :diff]))))
  (page corpus state (string "History of §" n) (string out) dev))

(defn revision-page [corpus state n r dev]
  (def total (length (get-in state [:revisions n])))
  (def body
    (try
      (let [a (content/parse-argument (r :text) n)]
        (put a :all-related (a :related))
        (argument-body corpus a))
      ([e] (string "<pre>" (esc (r :text)) "</pre>\n"))))
  (page corpus state (string "§" n ", revision " (r :seq))
        (string "<div class=\"banner\"><p>This is an old revision (" (r :seq) " of " total
                ") of &sect;" n ", as of " (esc (get-in r [:patch :header :date]))
                ". See the <a href=\"" (arg-href n) "\">current version</a> or the "
                "<a href=\"" n ".history.html\">full history</a>.</p></div>\n"
                body)
        dev))

(defn index-page [corpus state dev]
  (def out @"")
  (def fh (get-in corpus [:front :header]))
  (push out "<h1>" (inline corpus (fh :title)) "</h1>\n")
  (when (fh :subtitle) (push out "<p class=\"subtitle\">" (inline corpus (fh :subtitle)) "</p>\n"))
  (each [name bs] (get-in corpus [:front :sections])
    (push out "<h2 id=\"" (string/ascii-lower (string/replace-all " " "-" name)) "\">"
          (esc name) "</h2>\n" (blocks corpus bs)))
  (unless (empty? (corpus :problems))
    (push out "<div class=\"banner\"><p><b>Problems</b> (shown in preview; <code>folio check</code> fails on these):</p><ul>\n")
    (each p (corpus :problems) (push out "<li>" (esc p) "</li>\n"))
    (push out "</ul></div>\n"))
  (push out "<h2>Contents</h2>\n")
  (eachp [ci c] (corpus :categories)
    (push out "<h3>" (roman ci) ". " (esc c) "</h3>\n<table class=\"toc\">\n")
    (each n (corpus :numbers)
      (def a (get-in corpus [:args n]))
      (when (= c (a :category))
        (push out "<tr><td class=\"num\">&sect;" n ".</td><td><a href=\"" (arg-href n) "\">"
                     (inline corpus (a :title)) "</a>" (status-mark a) "</td>"
              "<td class=\"str\">" (esc (or (a :strength) "")) "</td></tr>\n")))
    (push out "</table>\n"))
  (page corpus state (fh :title) (string out) dev))

(defn sources-page [corpus state dev]
  (def cited-by @{})
  (each n (corpus :numbers)
    (each k (content/cited-keys (get-in corpus [:args n]))
      (unless (cited-by k) (put cited-by k @[]))
      (array/push (cited-by k) n)))
  (def out @"<h1>Sources</h1>\n<p>Works cited in the arguments and refutations, with the arguments that cite them.</p>\n<dl class=\"bib\">\n")
  (each k (sort-by |(string/ascii-lower (get-in corpus [:sources :by-key $ :short])) (get-in corpus [:sources :order]))
    (def s (get-in corpus [:sources :by-key k]))
    (push out "<dt id=\"" (esc k) "\">" (esc (s :short)) "</dt>\n<dd>" (reference corpus s))
    (when-let [ns (cited-by k)]
      (push out "<br><small>Cited in: "
                   (string/join (map |(string "<a href=\"" (arg-href $) "\">&sect;" $ "</a>") ns) ", ")
                   "</small>"))
    (push out "</dd>\n"))
  (push out "</dl>\n")
  (page corpus state "Sources" (string out) dev))

(defn changes-page [corpus state dev]
  (def out @"<h1>Recent Changes</h1>\n<p>Every recorded edit, newest first, from <code>patches/LEDGER</code>.</p>\n<table class=\"changes\">\n<tr><th>#</th><th>Date</th><th>Argument</th><th>Summary</th><th>Author</th></tr>\n")
  (each e (reverse (state :ledger))
    (def r (find |(= (e :seq) ($ :seq)) (get-in state [:revisions (e :n)] [])))
    (def h (if r (get-in r [:patch :header]) {}))
    (push out "<tr><td>" (e :entry) "</td><td>" (esc (string/slice (get h :date "?") 0 10)) "</td>"
                 "<td><a href=\"" (e :n) ".history.html#r" (e :seq) "\">&sect;" (e :n) " r" (e :seq) "</a></td>"
                 "<td>" (esc (get h :summary "")) "</td><td>" (esc (get h :author "")) "</td></tr>\n"))
  (push out "</table>\n")
  (page corpus state "Recent changes" (string out) dev))

(defn study-page [corpus state st dev]
  (def h (st :header))
  (def out @"")
  (push out "<p class=\"crumbs\"><a href=\"research.html\">Research</a> &rsaquo; " (esc (st :id)) "</p>\n"
        "<h1>" (inline corpus (or (h :title) (st :id))) "</h1>\n<table class=\"rev\">\n")
  (each [k label] [[:status "Status"] [:registered "Registered"] [:reported "Reported"] [:corpus "Corpus"] [:analyst "Analyst"]]
    (when (h k) (push out "<tr><th>" label "</th><td>" (inline corpus (h k)) "</td></tr>\n")))
  (when (h :arguments)
    (push out "<tr><th>Arguments</th><td>"
          (string/join (map |(let [n (scan-number (string/trim $))] (string "<a href=\"" n ".html\">&sect;" n "</a>"))
                            (string/split "," (h :arguments))) ", ")
          "</td></tr>\n"))
  (push out "<tr><th>Files</th><td><code>research/" (esc (st :id)) "/</code></td></tr>\n</table>\n")
  (each [name bs] (st :sections)
    (push out "<h2>" (esc name) "</h2>\n" (blocks corpus bs st)))
  (when (st :chart)
    (push out "<h2>Data</h2>\n<figure class=\"chart\">\n" (research/svg (st :chart) (h :chart-title)) "</figure>\n"))
  (page corpus state (or (h :title) (st :id)) (string out) dev))

(defn research-page [corpus state dev]
  (def out @"<h1>Research</h1>\n<p>Our own studies, mostly of base rates: how unusual is the fact an argument relies on, for a writer of the period? Each study states its question, its prediction and its method before any data is examined, and is committed to the repository in that form, so the registration date can be compared with the result. Predictions are not changed after registration; results are reported whichever way they fall. From the elegies study on, the rules for interpreting a result are written so that every possible result falls under exactly one of them.</p>\n<table class=\"changes\">\n<tr><th>Study</th><th>Status</th><th>Registered</th><th>Arguments</th></tr>\n")
  (eachp [id st] (corpus :studies)
    (def h (st :header))
    (push out "<tr><td><a href=\"study-" id ".html\">" (inline corpus (or (h :title) id)) "</a></td><td>"
          (esc (or (h :status) "")) "</td><td>" (esc (or (h :registered) "")) "</td><td>" (esc (or (h :arguments) "")) "</td></tr>\n"))
  (push out "</table>\n")
  (page corpus state "Research" (string out) dev))

(defn error-page [msg dev]
  (string "<!DOCTYPE html>\n<html><head><meta charset=\"utf-8\"><title>Build error</title>"
          "<link rel=\"stylesheet\" href=\"style.css\"></head><body>\n<h1>Build error</h1>\n<pre>"
          (esc msg) "</pre>\n"
          (if dev
            (string "<script>setInterval(function(){fetch('/__version').then(function(r){return r.text()})"
                    ".then(function(t){if(t!==\"" dev "\")location.reload()}).catch(function(){})},500)</script>")
            "")
          "</body></html>\n"))

(defn site
  "All pages of the site: a table of relative path -> content."
  [corpus state &opt dev]
  (def pages @{})
  (put pages "index.html" (index-page corpus state dev))
  (put pages "sources.html" (sources-page corpus state dev))
  (put pages "changes.html" (changes-page corpus state dev))
  (put pages "research.html" (research-page corpus state dev))
  (eachp [id st] (corpus :studies)
    (put pages (string "study-" id ".html") (study-page corpus state st dev)))
  (put pages "style.css" (slurp "static/style.css"))
  (each n (corpus :numbers)
    (put pages (string n ".html") (argument-page corpus state n dev))
    (put pages (string n ".history.html") (history-page corpus state n dev))
    (each r (get-in state [:revisions n] [])
      (put pages (string n ".r" (r :seq) ".html") (revision-page corpus state n r dev))))
  pages)
