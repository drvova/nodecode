# semver.janet -- versions and the ranges cell manifests require.
#
# SPDX-License-Identifier: MIT

(defn parse [v]
  (def core (first (string/split "-" (string/trim (string v) "v "))))
  (def parts (map |(or (scan-number $) 0) (string/split "." core)))
  [(get parts 0 0) (get parts 1 0) (get parts 2 0)])

(defn compare-versions [a b]
  (def [x y] [(parse a) (parse b)])
  (cond (< x y) -1 (> x y) 1 0))

(defn- one [v req]
  (def req (string/trim req))
  (cond
    (or (= req "") (= req "*")) true
    (string/has-prefix? ">=" req) (>= (compare-versions v (string/slice req 2)) 0)
    (string/has-prefix? "<=" req) (<= (compare-versions v (string/slice req 2)) 0)
    (string/has-prefix? ">" req) (> (compare-versions v (string/slice req 1)) 0)
    (string/has-prefix? "<" req) (< (compare-versions v (string/slice req 1)) 0)
    (string/has-prefix? "^" req)
    (let [b (parse (string/slice req 1)) a (parse v)]
      (and (>= (compare-versions v (string/slice req 1)) 0)
           (if (zero? (b 0)) (and (= (a 0) 0) (= (a 1) (b 1))) (= (a 0) (b 0)))))
    (string/has-prefix? "~" req)
    (let [b (parse (string/slice req 1)) a (parse v)]
      (and (>= (compare-versions v (string/slice req 1)) 0) (= (a 0) (b 0)) (= (a 1) (b 1))))
    (string/has-prefix? "=" req) (zero? (compare-versions v (string/slice req 1)))
    (zero? (compare-versions v req))))

(defn satisfies?
  "Whether version V meets REQ: a space-separated conjunction of >=, >, <=,
  <, =, ^ and ~ constraints, or *."
  [v req]
  (all |(one v $) (filter |(not= "" $) (string/split " " (string req)))))
