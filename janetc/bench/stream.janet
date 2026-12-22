# HTTP-like requests parsed out of a buffer that grows by network-sized chunks.
(def one (string "POST /items/42?x=1&y=2 HTTP/1.1\r\nHost: example.com\r\nUser-Agent: test/1.0\r\n"
                 "Accept: */*\r\nContent-Type: application/json\r\nContent-Length: 48\r\n\r\n"
                 "{\"name\":\"widget\",\"tags\":[\"a\",\"b\"],\"price\":12.50}"))
(def stream (string/repeat one 4000))
(defn parse-head [buf start end]
  (def eol (string/find "\r\n" buf start))
  (def [method path ver] (string/split " " (string/slice buf start eol)))
  (def headers @{})
  (var pos (+ eol 2))
  (while (< pos end)
    (def e (string/find "\r\n" buf pos))
    (def c (string/find ":" buf pos))
    (put headers (string/ascii-lower (string/slice buf pos c)) (string/trim (string/slice buf (+ c 1) e)))
    (set pos (+ e 2)))
  {:method method :path path :version ver :headers headers})
(defn run [chunk]
  (def buf @"")
  (var off 0) (var n 0) (var bytes 0) (var start 0)
  (while (< off (length stream))
    (buffer/push buf (string/slice stream off (min (length stream) (+ off chunk))))
    (+= off chunk)
    (var go true)
    (while go
      (def end (string/find "\r\n\r\n" buf start))
      (if (nil? end) (set go false)
        (do
          (def req (parse-head buf start (+ end 2)))
          (def len (scan-number (get-in req [:headers "content-length"])))
          (def body (+ end 4))
          (if (< (length buf) (+ body len)) (set go false)
            (do
              (+= bytes (length (string/slice buf body (+ body len))))
              (++ n)
              (set start (+ body len))))))))
  [n bytes (length buf)])
(pp (run 1460))
(pp (run 512))
(pp (run 100))
