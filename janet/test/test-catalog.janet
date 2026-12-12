# test-catalog.janet -- the models.dev disk cache: read, fetched behind a
# stale read, replaced atomically and never by a body that is not JSON.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/catalog)

(def home (scratch-home "catalog"))
(def path (util/path-join home "cache" "api.json"))
(os/setenv "NODECODE_MODELS_CATALOG" path)

# A local source: answers whatever BODY holds, counting requests.
(def served @{:body "" :hits 0})
(def server (net/listen "127.0.0.1" 0))
(def [_ port] (net/localname server))
(ev/go (fn [] (net/accept-loop server
  (fn [s]
    (defer (net/close s)
      (def buf @"")
      (while (not (string/find "\r\n\r\n" buf)) (unless (net/read s 4096 buf) (break)))
      (++ (served :hits))
      (def b (served :body))
      (net/write s (string "HTTP/1.1 200 OK\r\ncontent-length: " (length b) "\r\nconnection: close\r\n\r\n" b)))))))
(os/setenv "NODECODE_MODELS_CATALOG_URL" (string "http://127.0.0.1:" port "/api.json"))

(def doc `{"acme": {"models": {"m-1": {"family": "acme-fast", "cost": {"input": 1, "output": 2}}}}}`)

(defn await-fetch []
  (when-let [f (catalog/fetch-state :fiber)]
    (while (not (has-value? [:dead :error] (fiber/status f))) (ev/sleep 0.01))))

(deftest "an absent cache is fetched behind the read"
  (put served :body doc)
  (check (nil? (catalog/family "m-1")) "the first read answers what is there: nothing")
  (await-fetch)
  (check (util/file? path) "the fetch wrote the cache")
  (check (= "acme-fast" (catalog/family "m-1")) "the next read sees it")
  (check (nil? (catalog/fetch-failure))))

(deftest "a fresh cache is not fetched again"
  (def hits (served :hits))
  (catalog/family "m-1")
  (check (= hits (served :hits))))

(deftest "a body that is not a JSON object never replaces the catalog"
  (put served :body "<html>captive portal</html>")
  (def before (string (slurp path)))
  (check (try (do (catalog/fetch) false) ([e] (string/find "not a JSON object" e))))
  (check (= before (string (slurp path))) "the old copy still serves")
  (check (empty? (filter |(string/find ".part-" $) (os/dir (util/dirname path)))) "no partial file is left"))

(deftest "a stale cache is refetched, at most once per retry window"
  (put served :body (string/replace "acme-fast" "acme-new" doc))
  (put catalog/fetch-state :started nil)
  (os/touch path (- (os/time) (+ catalog/ttl-seconds 60)))
  (def hits (served :hits))
  (catalog/family "m-1")
  (await-fetch)
  (check (= (inc hits) (served :hits)) "one fetch")
  (check (= "acme-new" (catalog/family "m-1")))
  (os/touch path (- (os/time) (+ catalog/ttl-seconds 60)))
  (catalog/family "m-1")
  (await-fetch)
  (check (= (inc hits) (served :hits)) "not again inside the retry window"))

(deftest "an empty source fetches nothing"
  (unless (not-on-windows "an empty NODECODE_MODELS_CATALOG_URL"
                          "Windows holds no empty environment variable: setting one to \"\" removes it")
    (os/setenv "NODECODE_MODELS_CATALOG_URL" "")
    (check (nil? (catalog/catalog-url)))
    (check (nil? (catalog/refresh)))))

(net/close server)
(finish)
