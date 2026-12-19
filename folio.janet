# folio: build, serve and keep the history of the argument corpus.

(import ./src/content)
(import ./src/patchlog)
(import ./src/render)
(import ./src/book)
(import ./src/research)

(def usage
  ``usage: folio <command>

  serve [--port 8000]        live-reloading preview at http://127.0.0.1:8000/
  build [--out _site]        write the static site
  book                       write _book/book.typ and compile it to _book/book.pdf
  new [Title words...]       create the next numbered argument file
  status                     list arguments with unrecorded edits
  record N... -m SUMMARY     record edits to arguments N... as patches
  record --all -m SUMMARY    record every argument with unrecorded edits
  check                      verify the patch history (see also check.nu)

  record takes --author NAME; the default is $FOLIO_AUTHOR, then git's user.name.
``)

(defn die [& xs] (eprint ;xs) (os/exit 1))

(defn opts
  "Split args into a table of --flags (each taking a value) and positionals."
  [args]
  (def o @{:pos @[]})
  (var i 0)
  (while (< i (length args))
    (def a (args i))
    (cond
      (= a "--all") (put o :all true)
      (= a "-m") (do (put o :message (get args (+ i 1))) (++ i))
      (string/has-prefix? "--" a) (do (put o (keyword (string/slice a 2)) (get args (+ i 1))) (++ i))
      (array/push (o :pos) a))
    (++ i))
  o)

(defn build-pages
  "Render the whole site, or a single error page if anything is wrong."
  [&opt dev]
  (try
    (do
      (def state (patchlog/verify))
      (def corpus (content/load-corpus))
      (unless (empty? (state :errors))
        (error (string "the patch history is inconsistent:\n" (string/join (state :errors) "\n"))))
      [(render/site corpus state dev) nil])
    ([e] [@{"style.css" (slurp "static/style.css")} (string e)])))

(defn cmd-build [o]
  (def out (or (o :out) "_site"))
  (def [pages err] (build-pages))
  (when err (die err))
  (os/mkdir out)
  (each f (os/dir out)
    (unless (pages f) (os/rm (string out "/" f))))
  (eachp [path text] pages (spit (string out "/" path) text))
  (print "wrote " (length pages) " files to " out "/"))

(defn- watch-signature []
  (def parts @[])
  (defn add [path]
    (when-let [st (os/stat path)]
      (array/push parts (string path ":" (st :modified) ":" (st :size)))
      (when (= :directory (st :mode))
        (each f (sort (os/dir path)) (add (string path "/" f))))))
  (each p ["arguments" "patches" "sources.txt" "front.txt" "static" "research"] (add p))
  (string/join parts "|"))

(def- mime {"html" "text/html; charset=utf-8" "css" "text/css; charset=utf-8"})

(defn cmd-serve [o]
  (def port (or (o :port) "8000"))
  (var version 0)
  (var pages @{})
  (var err nil)
  (var sig nil)
  (defn rebuild []
    (++ version)
    (def [p e] (build-pages (string version)))
    (set pages p)
    (set err e)
    (print (os/strftime "%H:%M:%S") " build " version (if e (string ": ERROR\n" e) " ok")))
  (ev/spawn
    (forever
      (def s (watch-signature))
      (when (not= s sig) (set sig s) (rebuild))
      (ev/sleep 0.25)))
  (defn respond [conn status ctype body]
    (:write conn (string "HTTP/1.1 " status "\r\nContent-Type: " ctype
                         "\r\nContent-Length: " (length body)
                         "\r\nCache-Control: no-store\r\nConnection: close\r\n\r\n" body)))
  (defn handler [conn]
    (defer (:close conn)
      (when-let [req (:read conn 8192)
                 m (peg/match ~(* "GET " (<- (any (if-not (set " ?") 1)))) req)]
        (var path (string/slice (first m) 1))
        (when (empty? path) (set path "index.html"))
        (def ext (last (string/split "." path)))
        (cond
          (= path "__version") (respond conn "200 OK" "text/plain" (string version))
          (and err (= ext "html")) (respond conn "500 Build Error" (mime "html") (render/error-page err (string version)))
          (pages path) (respond conn "200 OK" (get mime ext "application/octet-stream") (pages path))
          (respond conn "404 Not Found" "text/plain" "not found")))))
  (net/server "127.0.0.1" port handler)
  (print "serving on http://127.0.0.1:" port "/"))

(defn cmd-book [o]
  (def state (patchlog/verify))
  (unless (empty? (state :errors)) (die (string/join (state :errors) "\n")))
  (def corpus (content/load-corpus))
  (unless (empty? (corpus :problems)) (die (string/join (corpus :problems) "\n")))
  (os/mkdir "_book")
  (os/mkdir "_book/charts")
  (eachp [id st] (corpus :studies)
    (when (st :chart)
      (spit (string "_book/charts/" id ".svg") (research/svg (st :chart) (get-in st [:header :chart-title])))))
  (spit "_book/book.typ" (book/typst-source corpus state))
  (print "wrote _book/book.typ")
  (def code (os/execute ["typst" "compile" "_book/book.typ" "_book/book.pdf"] :p))
  (unless (= 0 code) (os/exit code))
  (print "wrote _book/book.pdf"))

(defn cmd-new [o]
  (def nums (content/argument-files))
  # Numbers are never reused, including ones known only to the ledger.
  (def used (map |($ :n) (patchlog/read-ledger)))
  (def n (+ 1 (max 0 ;nums ;used)))
  (def path (content/arg-path n))
  (spit path (string "Argument: " n "\n"
                     "Title: " (if (empty? (o :pos)) "Untitled" (string/join (o :pos) " ")) "\n"
                     "Category: \n"
                     "Status: standing\n"
                     "Strength: \n"
                     "Authors: \n"
                     "Related: \n"
                     "Advanced-By: \n"
                     "\n"
                     "State the argument here.\n"
                     "\n"
                     "== Refutation ==\n"
                     "\n"
                     "State the refutation here.\n"))
  (print path))

(defn- git-user []
  (try
    (let [p (os/spawn ["git" "config" "user.name"] :p {:out :pipe})
          out (:read (p :out) :all)]
      (os/proc-wait p)
      (when out (string/trim out)))
    ([_] nil)))

(defn cmd-record [o]
  (def msg (o :message))
  (unless msg (die "record needs -m SUMMARY"))
  (def author (or (o :author) (os/getenv "FOLIO_AUTHOR") (git-user) (os/getenv "USER") "anonymous"))
  (def ns (if (o :all)
            ((patchlog/verify) :unrecorded)
            (map scan-number (o :pos))))
  (when (or (empty? ns) (some nil? ns)) (die "nothing to record"))
  (each n ns
    (try (print "recorded " (patchlog/record n msg author))
      ([e] (die e)))))

(defn cmd-status [o]
  (def state (patchlog/verify))
  (each e (state :errors) (print "ERROR " e))
  (each n (state :unrecorded) (print "unrecorded " (content/arg-path n)))
  (when (and (empty? (state :errors)) (empty? (state :unrecorded)))
    (print "clean: " (length (state :ledger)) " ledger entries")))

(defn cmd-check [o]
  (def state (patchlog/verify))
  (def problems @[;(state :errors)
                  ;(map |(string (content/arg-path $) " has unrecorded edits") (state :unrecorded))])
  (try (array/concat problems ((content/load-corpus) :problems))
    ([e] (array/push problems (string e))))
  (if (empty? problems)
    (print "ok: " (length (state :ledger)) " ledger entries verified")
    (die (string/join problems "\n"))))

(def- root
  (let [f (dyn :current-file)
        i (last (string/find-all "/" f))]
    (if i (string/slice f 0 i) ".")))

(defn main [_ & args]
  # Everything is relative to the project root.
  (os/cd root)
  (def [cmd & rest] args)
  (def o (opts rest))
  (case cmd
    "serve" (cmd-serve o)
    "build" (cmd-build o)
    "book" (cmd-book o)
    "new" (cmd-new o)
    "status" (cmd-status o)
    "record" (cmd-record o)
    "check" (cmd-check o)
    (die usage)))
