# SHA-256 (FIPS 180-4) in plain Janet.
#
# Janet's bitwise operators insist on int32 or uint32 depending on the
# operator, so 32-bit words are kept as non-negative doubles below 2^32 and
# the logical operators work on 16-bit halves, where both are happy.

(def- W 4294967296)
(def- H 65536)

(defn- hi [x] (math/floor (/ x H)))
(defn- lo [x] (mod x H))
(defn- add [& xs] (mod (sum xs) W))
(defn- xor [a b] (+ (* H (bxor (hi a) (hi b))) (bxor (lo a) (lo b))))
(defn- and32 [a b] (+ (* H (band (hi a) (hi b))) (band (lo a) (lo b))))
(defn- not32 [a] (- (- W 1) a))
(defn- shr [x n] (math/floor (/ x (math/pow 2 n))))
(defn- rotr [x n]
  (def p (math/pow 2 n))
  (+ (math/floor (/ x p)) (* (mod x p) (/ W p))))

(def- K
  [0x428a2f98 0x71374491 0xb5c0fbcf 0xe9b5dba5 0x3956c25b 0x59f111f1 0x923f82a4 0xab1c5ed5
   0xd807aa98 0x12835b01 0x243185be 0x550c7dc3 0x72be5d74 0x80deb1fe 0x9bdc06a7 0xc19bf174
   0xe49b69c1 0xefbe4786 0x0fc19dc6 0x240ca1cc 0x2de92c6f 0x4a7484aa 0x5cb0a9dc 0x76f988da
   0x983e5152 0xa831c66d 0xb00327c8 0xbf597fc7 0xc6e00bf3 0xd5a79147 0x06ca6351 0x14292967
   0x27b70a85 0x2e1b2138 0x4d2c6dfc 0x53380d13 0x650a7354 0x766a0abb 0x81c2c92e 0x92722c85
   0xa2bfe8a1 0xa81a664b 0xc24b8b70 0xc76c51a3 0xd192e819 0xd6990624 0xf40e3585 0x106aa070
   0x19a4c116 0x1e376c08 0x2748774c 0x34b0bcb5 0x391c0cb3 0x4ed8aa4a 0x5b9cca4f 0x682e6ff3
   0x748f82ee 0x78a5636f 0x84c87814 0x8cc70208 0x90befffa 0xa4506ceb 0xbef9a3f7 0xc67178f2])

(defn- pad [msg]
  (def bits (* 8 (length msg)))
  (def b (buffer msg))
  (buffer/push-byte b 0x80)
  (while (not= 56 (mod (length b) 64)) (buffer/push-byte b 0))
  # 64-bit big-endian length; messages here are far below 2^53 bits.
  (var v bits)
  (def len-bytes @[])
  (repeat 8
    (array/insert len-bytes 0 (mod v 256))
    (set v (math/floor (/ v 256))))
  (each x len-bytes (buffer/push-byte b x))
  b)

(defn sha256
  "Hex SHA-256 digest of a string or buffer."
  [msg]
  (def h @[0x6a09e667 0xbb67ae85 0x3c6ef372 0xa54ff53a
           0x510e527f 0x9b05688c 0x1f83d9ab 0x5be0cd19])
  (def b (pad msg))
  (def w (array/new-filled 64 0))
  (loop [off :range [0 (length b) 64]]
    (for t 0 16
      (def i (+ off (* 4 t)))
      (put w t (+ (* 16777216 (b i)) (* 65536 (b (+ i 1))) (* 256 (b (+ i 2))) (b (+ i 3)))))
    (for t 16 64
      (def x (w (- t 15)))
      (def y (w (- t 2)))
      (def s0 (xor (xor (rotr x 7) (rotr x 18)) (shr x 3)))
      (def s1 (xor (xor (rotr y 17) (rotr y 19)) (shr y 10)))
      (put w t (add (w (- t 16)) s0 (w (- t 7)) s1)))
    (var [a bb c d e f g hh] h)
    (for t 0 64
      (def S1 (xor (xor (rotr e 6) (rotr e 11)) (rotr e 25)))
      (def ch (xor (and32 e f) (and32 (not32 e) g)))
      (def t1 (add hh S1 ch (K t) (w t)))
      (def S0 (xor (xor (rotr a 2) (rotr a 13)) (rotr a 22)))
      (def maj (xor (xor (and32 a bb) (and32 a c)) (and32 bb c)))
      (def t2 (add S0 maj))
      (set hh g) (set g f) (set f e) (set e (add d t1))
      (set d c) (set c bb) (set bb a) (set a (add t1 t2)))
    (eachp [i v] [a bb c d e f g hh]
      (put h i (add (h i) v))))
  (string/join (map |(string/format "%08x" $) h)))
