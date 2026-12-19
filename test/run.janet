(import ../src/sha256 :prefix "")
(import ../src/diff)
(import ../src/text)

(var failures 0)
(defn check [name ok]
  (unless ok (++ failures) (eprint "FAIL " name)))

# SHA-256 test vectors (FIPS 180-4 examples).
(check "sha empty" (= (sha256 "") "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"))
(check "sha abc" (= (sha256 "abc") "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"))
(check "sha 448 bits"
       (= (sha256 "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")
          "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"))

# Diff/apply round trips on random edits.
(def rng (math/rng 1616))
(defn rand-lines [n] (seq [_ :range [0 n]] (string "l" (math/rng-int rng 6))))
(for t 0 500
  (def a (rand-lines (math/rng-int rng 20)))
  (def b (rand-lines (math/rng-int rng 20)))
  (def d (diff/hunks a b))
  (def got (try (diff/apply-hunks a d) ([e] e)))
  (unless (deep= got (array ;b))
    (check (string "roundtrip " t ": " (string/format "%j -> %j" a b)) false)
    (break)))

(check "apply refuses mismatched context"
       (nil? (try (diff/apply-hunks @["x" "y"] (diff/hunks @["a" "b"] @["a" "c"])) ([_] nil))))

# Inline markup.
(check "inline cite"
       (deep= (text/parse-inline "As noted [price2001, 112; chambers1930] in #12, _Hamlet_ x_y.")
              @[[:text "As noted "] [:cite @[@["price2001" "112"] @["chambers1930"]]]
                [:text " in "] [:xref 12] [:text ", "] [:ital "Hamlet"] [:text " x_y."]]))
(check "bracket text is not a cite" (deep= (text/parse-inline "[sic]") @[[:text "[sic]"]]))

(check "sections"
       (= 2 (length (text/parse-sections "One.\n\n== Refutation ==\n\nTwo.\n" "Argument"))))

(if (= 0 failures)
  (print "all tests passed")
  (do (eprint failures " failure(s)") (os/exit 1)))
