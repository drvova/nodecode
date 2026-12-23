# base64 and hex, encode and decode, with buffers and bit operations.
(def alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
(def rev (let [a (array/new-filled 256 0)] (eachp [i c] alphabet (put a c i)) a))
(defn b64 [data]
  (def out (buffer/new (* 4 (div (+ (length data) 2) 3))))
  (def n (length data))
  (loop [i :range [0 n 3]]
    (def a (in data i))
    (def b (get data (+ i 1) 0))
    (def c (get data (+ i 2) 0))
    (def v (bor (blshift a 16) (blshift b 8) c))
    (buffer/push out (alphabet (brshift v 18)) (alphabet (band 63 (brshift v 12))))
    (buffer/push out (if (< (+ i 1) n) (alphabet (band 63 (brshift v 6))) 61))
    (buffer/push out (if (< (+ i 2) n) (alphabet (band 63 v)) 61)))
  out)
(defn unb64 [s]
  (def out @"")
  (loop [i :range [0 (length s) 4]]
    (def v (bor (blshift (rev (s i)) 18) (blshift (rev (s (+ i 1))) 12) (blshift (rev (s (+ i 2))) 6) (rev (s (+ i 3)))))
    (buffer/push-byte out (brshift v 16))
    (unless (= 61 (s (+ i 2))) (buffer/push-byte out (band 255 (brshift v 8))))
    (unless (= 61 (s (+ i 3))) (buffer/push-byte out (band 255 v))))
  out)
(defn hex [s] (def b @"") (each c s (buffer/push b (string/format "%02x" c))) b)
(defn unhex [s] (def b @"") (loop [i :range [0 (length s) 2]] (buffer/push-byte b (scan-number (string/slice s i (+ i 2)) 16))) b)
(def data (string/from-bytes ;(seq [i :range [0 10000]] (% (* i 7919) 251))))
(var t 0)
(for i 0 30
  (def e (b64 data))
  (def d (unb64 e))
  (assert (= (string d) data))
  (+= t (length e)))
(for i 0 15
  (def h (hex data))
  (assert (= data (string (unhex h))))
  (+= t (length h)))
(print t)
(print (b64 "hello world") " " (hex "hello") " " (unb64 (b64 "abcd")))
