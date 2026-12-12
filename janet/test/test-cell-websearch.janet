# test-cell-websearch.janet -- the websearch cell end to end: every engine
# and reader answered by a local HTTP server standing in for the remote API,
# the extractor, the merge, the fetch cache.
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's tools/nodecode-websearch/test/cell-test.lisp
# (MIT, nodecode-ai/cells).  Upstream stubs the cell's one HTTP function; here
# the cell's endpoint table points at a stub server, so the real request path
# (headers, bodies, redirects, the byte cap) runs too.

(use /test/harness)
(import /test/stub-http)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/store)
(import /nodecode/registry)
(import /nodecode/exec)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)

(def home (scratch-home "cell-websearch"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)

# ------------------------------------------------------------- the stub

(def script @{:status nil :body nil :type nil :headers nil})
(var server nil)

(defn- pick [v req] (if (function? v) (v req) v))

(set server
     (stub-http/start
       (fn [req]
         (def status (or (pick (script :status) req) 200))
         (def body (or (pick (script :body) req) ""))
         (def type (pick (script :type) req))
         @{:status status :body body
           :headers (merge (if (= type :none) {} {"content-type" (or type "application/json")})
                           (or (pick (script :headers) req) {}))})))

(def base (server :url))
(defn page [path] (string base "/e/" path))

(defn scripted
  "Answer every request from now on with these: STATUS, BODY, TYPE may each
  be a function of the request."
  [&named status body type headers]
  (array/clear (server :requests))
  (put script :status status) (put script :body body) (put script :type type) (put script :headers headers))

(defn calls [] (server :requests))
(defn called [needle] (filter |(string/find needle ($ :target)) (calls)))
(defn header [req name] (get-in req [:headers name]))
(defn body-json [req] (json/decode (req :body)))

(defn by-path
  "A script answering by request path: the value after the first NEEDLE the
  path contains, else DEFAULT."
  [fallback & pairs]
  (fn [req]
    (var v fallback)
    (var done false)
    (loop [[needle value] :in (partition 2 pairs) :until done]
      (when (string/find needle (req :target)) (set v value) (set done true)))
    v))

# ------------------------------------------------------------- the cell

(def cell (cells/install "websearch"))
(defn env [] (get-in cells/state [:cells "websearch" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn cell-var [name] (get (env) (symbol name)))

(defn start
  "Restart the cell on the websearch section SECTION (brave keyed by default)."
  [&opt section]
  (config/set-in! ["websearch"] nil)
  (config/set-in! ["websearch"] (or section {"providers" {"brave" {"api_key" "brave-key"}}}))
  (cells/reload-cell "websearch")
  (def e (env))
  (eachp [k v] (cell-fn "endpoints")
    (def path (get {"brave" "/brave" "exa" "/exa-answer" "tavily" "/tavily" "deepseek" "/deepseek"
                    "duckduckgo" "/duckduckgo" "firecrawl" "/firecrawl/search"
                    "firecrawl-scrape" "/firecrawl/scrape" "exa-mcp" "/exa-mcp"
                    "arxiv" "/arxiv" "jina" "/jina/"} k))
    (put (cell-fn "endpoints") k (string base path)))
  (get-in cells/state [:cells "websearch" :status]))

(def keyless {"providers" {}})

(defn search [& args] ((cell-fn "search") ;args))
(defn fetch [& args] ((cell-fn "fetch") ;args))

(defn refusal
  "The WEBSEARCH-ERROR text of calling F, its prefix gone, or nil."
  [f]
  (try (do (f) nil)
    ([e] (let [s (string e)]
           (if (string/has-prefix? "WEBSEARCH-ERROR: " s) (string/slice s 17) (string "unprefixed: " s))))))

(defn has? [text needle] (and (bytes? text) (string/find needle text)))

# ------------------------------------------------------------- fixtures

(defn brave-body [& rows]
  (json/encode {"web" {"results" (seq [[title url description age] :in rows]
                                   (merge {"title" title "url" url "description" description}
                                          (if age {"page_age" age} {})))}}))

(defn exa-sse [text]
  (string "event: message\ndata: " (json/encode {"result" {"content" [{"type" "text" "text" text}]}}) "\n\n"))

(defn exa-blocks [& rows]
  (string/join (seq [[title url highlights published] :in rows]
                 (string "Title: " title "\nURL: " url "\nPublished: " (or published "N/A")
                         "\nAuthor: N/A\nHighlights:\n" highlights))
               "\n\n---\n\n"))

(defn ddg-page [& rows]
  (def out @"<html><body><div id=\"links\" class=\"results\">")
  (each [title href snippet ad] rows
    (buffer/push out "<div class=\"result results_links results_links_deep " (if ad "result--ad " "") "web-result \">"
                 "<div class=\"links_main links_deep result__body\"><h2 class=\"result__title\">"
                 "<a rel=\"nofollow\" class=\"result__a\" href=\"" href "\">" title "</a></h2>"
                 "<div class=\"result__extras\"><div class=\"result__extras__url\"><a class=\"result__url\" href=\"" href "\">host</a></div></div>"
                 "<a class=\"result__snippet\" href=\"" href "\">" snippet "</a></div></div>"))
  (buffer/push out "</div></body></html>")
  (string out))

(defn arxiv-feed [& rows]
  (def out @"")
  (buffer/push out "<?xml version='1.0' encoding='UTF-8'?>\n<feed xmlns=\"http://www.w3.org/2005/Atom\">\n"
               "  <title>arXiv Query: search_query=all:q&amp;id_list=&amp;start=0</title>\n"
               "  <opensearch:totalResults>" (string (length rows)) "</opensearch:totalResults>")
  (each [id title summary published] rows
    (buffer/push out "\n  <entry>\n    <id>http://arxiv.org/abs/" id "</id>\n    <title>" title "</title>\n"
                 "    <link href=\"https://arxiv.org/abs/" id "\" rel=\"alternate\" type=\"text/html\"/>\n"
                 "    <summary>" summary "</summary>\n    <published>" published "</published>\n"
                 "    <author><name>A. Author</name></author>\n  </entry>"))
  (buffer/push out "\n</feed>")
  (string out))

(defn firecrawl-body [& rows]
  (json/encode {"success" true
                "data" {"web" (seq [[i [title url description]] :pairs rows]
                                {"title" title "url" url "description" description "position" (inc i)})}}))

(defn scrape-body [markdown &named title status]
  (json/encode {"success" true "data" {"markdown" markdown
                                       "metadata" {"title" (or title "Scraped") "statusCode" (or status 200)}}}))

(defn engine-body [&named brave arxiv ddg firecrawl exa]
  (by-path "" "/brave" (or brave "") "/arxiv" (or arxiv "") "/duckduckgo" (or ddg (ddg-page))
           "/firecrawl" (or firecrawl (firecrawl-body)) "/exa" (or exa (exa-sse "nothing parseable"))))

(defn engine-type [req]
  (cond (string/find "/duckduckgo" (req :target)) "text/html"
        (string/find "/arxiv" (req :target)) "application/atom+xml"
        (string/find "/exa-mcp" (req :target)) "text/event-stream"
        "application/json"))

(defn engine-order []
  (seq [c :in (calls)]
    (find |(string/find $ (c :target)) ["/brave" "/duckduckgo" "/firecrawl" "/exa"])))

# ------------------------------------------------------------- lifecycle and config

(deftest "websearch: the shipped cell installs, (help :web) is the primer"
  (check (= :loaded (cell :status)) (string "loaded: " (cell :error)))
  (check (= :loaded (start)))
  (check (= (cell-fn "primer") (cells/help-text :web)) "(help :web) is the primer")
  (def [out] (exec/run @{"form" "(help :web)"} :session-id "s-web" :cwd home))
  (check (has? out "web/search") "help reaches eval"))

(deftest "websearch: a bad section refuses the start"
  (each section [{"provider" "nope"} {"provider" "tavily"} {"max_results" 0}
                 {"fetch" {"reader" "bogus"}} {"providers" "x"}
                 {"providers" {"brave" {"api_key" 42}}} {"fetch" {"limit" 10}}]
    (check (= :failed (start section)) (string/format "refused %j" section)))
  (check (= :loaded (start))))

(deftest "websearch: the default provider"
  (defn picks [section] (start section) ((cell-var "settings") :ref 0) )
  (defn provider-of [section] (start section) (get (get-in (cell-var "settings") [:ref 0]) :provider))
  (check (= "tavily" (provider-of {"providers" {"tavily" {"api_key" "t"}}})) "the only key")
  (check (= "brave" (provider-of {"providers" {"exa" {"api_key" "e"} "brave" {"api_key" "b"}}})) "brave first")
  (check (= "exa" (provider-of {"providers" {"exa" {"api_key" "e"} "brave" {"api_key" "b"}} "provider" "exa"})) "named wins")
  (check (= "duckduckgo" (provider-of keyless)) "no key: duckduckgo")
  (check (= "exa" (provider-of {"providers" {} "provider" "exa"})) "exa without a key")
  (check (= "duckduckgo" (provider-of {"providers" {"brave" {"api_key" "b"}} "provider" "duckduckgo"})))
  (check (= "firecrawl" (provider-of {"providers" {"brave" {"api_key" "b"}} "provider" "firecrawl"})))
  (check (= "arxiv" (provider-of {"providers" {} "provider" "arxiv"}))))

# ------------------------------------------------------------- search: keyed providers

(deftest "websearch: brave request and render"
  (start)
  (scripted :body (brave-body ["One" "https://a/1" "first snippet" "2026-09-01T10:00:00"]
                              ["Two" "https://a/2" "second snippet"] ["Three" "https://a/3" ""]))
  (def text (search "lisp sbcl" :n 3))
  (check (= 1 (length (calls))) "the keyed provider answered alone")
  (def c (first (calls)))
  (check (= "GET" (c :method)))
  (check (= "/brave?q=lisp%20sbcl&count=3" (c :target)) "query and count")
  (check (= "brave-key" (header c "x-subscription-token")) "brave header")
  (check (empty? (c :body)) "no body on GET")
  (check (= "1. One — first snippet (2026-09-01)\n   https://a/1\n\n2. Two — second snippet\n   https://a/2\n\n3. Three\n   https://a/3" text)))

(deftest "websearch: exa request and answer"
  (start {"providers" {"brave" {"api_key" "b-key"} "exa" {"api_key" "exa-key"}}})
  (scripted :body (json/encode {"answer" "  Exa says so.  "
                                "citations" (seq [i :range [1 6]]
                                              {"title" (string "C" i) "url" (string "https://c/" i) "text" "t"
                                               "publishedDate" (string "2026-01-0" i "T00:00:00.000Z")})}))
  (def text (search "q" :provider "exa" :n 2))
  (def c (first (calls)))
  (check (= "POST" (c :method)))
  (check (= "/exa-answer" (c :path)))
  (check (= "exa-key" (header c "x-api-key")))
  (check (= "q" ((body-json c) "query")))
  (check (= 1 (length (calls))))
  (check (string/has-prefix? "Exa says so.\n\n1. C1 — t (2026-01-01)\n   https://c/1" text) "answer first, trimmed")
  (check (not (has? text "C3")) "n caps the citations"))

(deftest "websearch: tavily request and answer"
  (start {"providers" {"tavily" {"api_key" "tavily-key"}} "provider" "tavily" "max_results" 4})
  (scripted :body (json/encode {"answer" "Tavily answer"
                                "results" [{"title" "R" "url" "https://r/1" "content" "c" "published_date" "2025-12-31"}]}))
  (def text (search "q"))
  (def c (first (calls)))
  (def b (body-json c))
  (check (= "/tavily" (c :path)))
  (check (= "Bearer tavily-key" (header c "authorization")))
  (check (= "q" (b "query")))
  (check (= 4 (b "max_results")) "max_results from config")
  (check (= "basic" (b "include_answer")))
  (check (= "Tavily answer\n\n1. R — c (2025-12-31)\n   https://r/1" text)))

(defn deepseek-body [closing & results]
  (json/encode {"type" "message" "role" "assistant"
                "content" [{"type" "text" "text" "I'll search the web."}
                           {"type" "server_tool_use" "id" "s1" "name" "web_search" "input" {"query" "q"}}
                           {"type" "web_search_tool_result" "tool_use_id" "s1"
                            "content" (seq [[title url age] :in results]
                                        (merge {"type" "web_search_result" "title" title "url" url "encrypted_content" "x"}
                                               (if age {"page_age" age} {})))}
                           {"type" "text" "text" closing}]}))

(deftest "websearch: deepseek request and answer"
  (start {"providers" {"brave" {"api_key" "b-key"} "deepseek" {"api_key" "ds-key"}} "provider" "deepseek"})
  (scripted :body (deepseek-body (string "ANSWER: Alpha leads.\n"
                                         "{\"url\": \"https://b/2\", \"summary\": \"Second page.\", \"date\": \"2026-10-01\"}\n"
                                         "{\"url\": \"https://made/up\", \"summary\": \"From memory.\", \"date\": \"\"}")
                                 ["B1" "https://b/1" nil] ["B2" "https://b/2" nil]
                                 ["B3" "https://b/3" "2026-09-30"] ["B4" "https://b/4" nil]))
  (def text (search "example query" :n 3))
  (check (= 1 (length (calls))))
  (def c (first (calls)))
  (def b (body-json c))
  (check (= "/deepseek" (c :path)))
  (check (= "ds-key" (header c "x-api-key")))
  (check (= "2023-06-01" (header c "anthropic-version")))
  (check (= "deepseek-v4-flash" (b "model")))
  (check (= "web_search_20250305" (get-in b ["tools" 0 "type"])))
  (check (has? (get-in b ["messages" 0 "content"]) "example query"))
  (check (= "Alpha leads.\n\n1. B2 — Second page. (2026-10-01)\n   https://b/2\n\n2. B1\n   https://b/1\n\n3. B3 (2026-09-30)\n   https://b/3" text))
  (check (not (has? text "made/up")) "a url the search never returned is not a hit"))

(deftest "websearch: provider-key is the search key another cell reads"
  (start {"providers" {"brave" {"api_key" "b-key"} "deepseek" {"api_key" "ds-key"}}})
  (def pk (cell-fn "provider-key"))
  (check (= "ds-key" (pk "deepseek")))
  (check (= "b-key" (pk "brave")))
  (check (nil? (pk "tavily")))
  (check (nil? (pk nil)))
  (def [out] (exec/run @{"form" "(web/provider-key \"brave\")"} :session-id "s-web" :cwd home))
  (check (has? out "b-key") "bound in eval")
  (cells/unload-cell "websearch")
  (check (nil? (pk "deepseek")) "none once the cell has stopped")
  (check (= :loaded (start))))

(deftest "websearch: deepseek without a search advances to the floor"
  (start {"providers" {"deepseek" {"api_key" "ds-key"}}})
  (scripted :type engine-type
            :body (by-path "" "/deepseek" (json/encode {"content" [{"type" "text" "text" "From memory."}]})
                           "/duckduckgo" (ddg-page ["D" "https://d/" "from duckduckgo"])
                           "/firecrawl" (firecrawl-body) "/exa" (exa-sse "nothing parseable")))
  (def text (search "q"))
  (check (= "/deepseek" ((first (calls)) :path)) "deepseek asked first")
  (check (string/has-prefix? "[deepseek: ran no web search]" text))
  (check (has? text "1. D — from duckduckgo\n   https://d/"))
  (scripted :type engine-type
            :status (by-path 200 "/deepseek" 401)
            :body (by-path "" "/deepseek" "bad key ds-key" "/duckduckgo" (ddg-page ["D" "https://d/" "d"])
                           "/firecrawl" (firecrawl-body) "/exa" (exa-sse "nothing parseable")))
  (def text (search "q"))
  (check (string/has-prefix? "[deepseek: HTTP 401: bad key [redacted]]" text) "a refusal is a note, redacted")
  (check (not (has? text "ds-key"))))

(deftest "websearch: the render clips lines, not pages"
  (start)
  (scripted :body (brave-body ["T" "https://a" "  a\n\nb\t\tc   d "]))
  (check (has? (search "q") "1. T — a b c d\n   https://a") "one line")
  (scripted :body (brave-body ;(seq [i :range [0 10]] [(string/repeat "t" 200) (string "https://a/" i) (string/repeat "s" 3000)])))
  (def text (search "q" :n 10))
  (check (has? text "\n10. ") "ten hits")
  (check (has? text (string (string/repeat "s" 160) "…\n")) "snippet cut at 160")
  (check (has? text (string (string/repeat "t" 90) "… — ")) "title cut at 90")
  (check (<= ((cell-fn "ulen") text) 3000) "fits the cap")
  (check (not (has? text "truncated"))))

(deftest "websearch: n is clamped and defaults"
  (start {"providers" {"brave" {"api_key" "brave-key"}} "max_results" 7})
  (scripted :body (brave-body ["T" "https://a" "s"]))
  (search "q" :n 50) (search "q") (search "q" :n 0)
  (def cs (calls))
  (check (has? ((cs 0) :target) "count=10") "50 clamps to 10")
  (check (has? ((cs 1) :target) "count=7") "absent n reads max_results")
  (check (has? ((cs 2) :target) "count=1") "0 clamps to 1"))

# ------------------------------------------------------------- search: the chain

(deftest "websearch: a keyed failure advances to the floor"
  (start)
  (scripted :type engine-type :status (by-path 200 "/brave" 401)
            :body (engine-body :brave "invalid token brave-key"
                               :ddg (ddg-page ["D" "https://d/" "from duckduckgo"])
                               :firecrawl (firecrawl-body ["F" "https://f/" "from firecrawl"])
                               :exa (exa-sse (exa-blocks ["E" "https://e/" "from exa"]))))
  (def text (search "q"))
  (check (deep= @["/brave" "/duckduckgo" "/firecrawl" "/exa"] (engine-order)) "brave, then the floor in order")
  (check (string/has-prefix? "[brave: HTTP 401: invalid token [redacted]]" text))
  (check (not (has? text "brave-key")))
  (check (has? text "1. D — from duckduckgo\n   https://d/"))
  (check (has? text "2. F — from firecrawl\n   https://f/"))
  (check (has? text "3. E — from exa\n   https://e/"))
  (scripted :type engine-type
            :body (engine-body :brave (brave-body) :ddg (ddg-page ["D" "https://d/" "d"])
                               :exa (exa-sse (exa-blocks ["E" "https://e/" "e"]))))
  (def text (search "q"))
  (check (string/has-prefix? "[brave: no results]" text))
  (check (has? text "1. D"))
  (scripted :type engine-type
            :body (engine-body :brave "<html>oops</html>" :ddg (ddg-page ["D" "https://d/" "d"])
                               :exa (exa-sse (exa-blocks ["E" "https://e/" "e"]))))
  (check (string/has-prefix? "[brave: answered with something that is not JSON]" (search "q"))))

(deftest "websearch: every engine failing is one error"
  (start)
  (scripted :status 500 :body "down brave-key")
  (def why (refusal |(search "q")))
  (check (= 4 (length (calls))) "all four asked")
  (check (has? why "no engine answered \"q\""))
  (check (has? why "brave: HTTP 500"))
  (check (has? why "duckduckgo: HTTP 500"))
  (check (has? why "firecrawl: HTTP 500"))
  (check (has? why "exa: HTTP 500"))
  (check (has? why "[redacted]"))
  (check (not (has? why "brave-key")))
  (def seam (cell-var "http-call"))
  (def real (get-in seam [:ref 0]))
  (put-in seam [:ref 0] (fn [&] (error "dns failed while sending brave-key")))
  (def why (refusal |(search "q")))
  (check (and why (not (has? why "brave-key"))))
  (check (has? why "dns failed") "and keeps its text")
  # The turn's cancel passes through untouched.
  (put-in seam [:ref 0] (fn [&] (error registry/cancel-signal)))
  (check (= registry/cancel-signal (try (search "q") ([e] e))) "cancel passes through")
  (put-in seam [:ref 0] real))

(deftest "websearch: an unknown provider is an error, an unkeyed one a note"
  (start)
  (scripted :type engine-type
            :body (engine-body :brave (brave-body ["B" "https://b/" "b"]) :ddg (ddg-page ["D" "https://d/" "d"])
                               :firecrawl (firecrawl-body ["F" "https://f/" "f"])
                               :exa (exa-sse (exa-blocks ["E" "https://e/" "e"]))))
  (check (has? (refusal |(search "q" :provider "bing")) "brave, exa, tavily, deepseek, duckduckgo, firecrawl, arxiv"))
  (check (empty? (calls)) "no call")
  (check (= "[tavily has no api_key (websearch.providers.tavily.api_key); answered without it]\n\n1. B — b\n   https://b/"
            (search "q" :provider "tavily")))
  (check (= 1 (length (calls))))
  (check (= "1. D — d\n   https://d/\n\n2. F — f\n   https://f/\n\n3. E — e\n   https://e/" (search "q" :provider "duckduckgo")))
  (check (= 1 (length (called "/brave"))) "brave not asked again")
  (check (string/has-prefix? "1. F — f" (search "q" :provider "firecrawl")) "the named floor engine leads")
  (check (has? ((last (array/slice (calls) -4 -3)) :target) "/firecrawl") "and is asked first"))

# ------------------------------------------------------------- search: arxiv

(deftest "websearch: arxiv request and parse"
  (start keyless)
  (scripted :type "application/atom+xml"
            :body (arxiv-feed ["2203.16487v6" "Speculative Decoding: Exploiting Speculative Execution"
                               "We propose Speculative Decoding (SpecDec) &amp; more." "2022-03-30T17:27:09Z"]
                              ["2605.01106v1" "A Second Paper" "Another abstract." "2026-05-01T09:00:00Z"]))
  (def text (search "speculative decoding" :provider "arxiv"))
  (check (= 1 (length (calls))) "no floor engine asked")
  (def c (first (calls)))
  (check (= "GET" (c :method)))
  (check (string/has-prefix? "/arxiv?search_query=" (c :target)))
  (check (has? (c :target) "all%3Aspeculative%20AND%20all%3Adecoding"))
  (check (has? (c :target) "max_results=5"))
  (check (= "1. Speculative Decoding: Exploiting Speculative Execution — We propose Speculative Decoding (SpecDec) & more. (2022-03-30)\n   https://arxiv.org/abs/2203.16487v6\n\n2. A Second Paper — Another abstract. (2026-05-01)\n   https://arxiv.org/abs/2605.01106v1"
            text))
  (def shaped (cell-fn "arxiv-query"))
  (check (= "all:speculative AND all:decoding" (shaped "speculative decoding")))
  (check (= "ti:transformer" (shaped "  ti:transformer ")))
  (check (= "all:diffusion" (shaped "diffusion")))
  (scripted :type engine-type :status (by-path 200 "/arxiv" 503)
            :body (engine-body :arxiv "rate limited" :ddg (ddg-page ["D" "https://d/" "d"])
                               :firecrawl (firecrawl-body ["F" "https://f/" "f"])))
  (def text (search "q" :provider "arxiv"))
  (check (string/has-prefix? "[arxiv: HTTP 503: rate limited]" text))
  (check (has? text "1. D — d")))

# ------------------------------------------------------------- search: the public floor

(deftest "websearch: duckduckgo request and parse"
  (start keyless)
  (scripted :type engine-type
            :body (engine-body :ddg (ddg-page ["Understanding the <b>Firefly</b> clock sync"
                                               "//duckduckgo.com/l/?uddg=https%3A%2F%2Fcloud.google.com%2Fblog%2Ffirefly&amp;rut=abc"
                                               "Firefly is a <b>clock</b> synchronization &amp; system."]
                                              ["Sponsored" "https://ads.example/" "buy now" true]
                                              ["Adobe Firefly" "https://www.adobe.com/products/firefly.html" "Create and edit images."]
                                              ["Dup" "https://www.adobe.com/products/firefly.html" "again"]
                                              ["Relative" "/no-scheme" "skipped"])))
  (def text (search "Firefly Google DeepMind" :n 8))
  (def c (first (called "/duckduckgo")))
  (check (= "POST" (c :method)))
  (check (= "q=Firefly%20Google%20DeepMind&kl=us-en" (c :body)) "the form")
  (check (= "application/x-www-form-urlencoded" (header c "content-type")))
  (check (= (cell-fn "user-agent") (header c "user-agent")) "browser UA")
  (check (= "navigate" (header c "sec-fetch-mode")))
  (check (= "en-US,en;q=0.9" (header c "accept-language")))
  (check (= "https://html.duckduckgo.com/" (header c "referer")))
  (check (= "1. Understanding the Firefly clock sync — Firefly is a clock synchronization & system.\n   https://cloud.google.com/blog/firefly\n\n2. Adobe Firefly — Create and edit images.\n   https://www.adobe.com/products/firefly.html"
            text))
  (scripted :type engine-type :status (by-path 200 "/duckduckgo" 202)
            :body (engine-body :ddg "<html>anomaly</html>" :exa (exa-sse (exa-blocks ["E" "https://e/" "e"]))))
  (def text (search "q"))
  (check (string/has-prefix? "[duckduckgo: HTTP 202, its bot challenge]" text))
  (check (has? text "1. E — e")))

(deftest "websearch: firecrawl request and parse"
  (start keyless)
  (scripted :type engine-type
            :body (engine-body :firecrawl (firecrawl-body ["One" "https://one/" "first"] ["Two" "https://two/" "second"])))
  (def text (search "q" :n 5))
  (def c (first (called "/firecrawl")))
  (def b (body-json c))
  (check (= "/firecrawl/search" (c :path)))
  (check (nil? (header c "authorization")) "keyless")
  (check (= "q" (b "query")))
  (check (= 10 (b "limit")) "the floor's window")
  (check (= "web" (get-in b ["sources" 0 "type"])))
  (check (= "1. One — first\n   https://one/\n\n2. Two — second\n   https://two/" text))
  (scripted :type engine-type
            :body (engine-body :ddg (ddg-page ["D" "https://d/" "d"]) :firecrawl (json/encode {"error" "rate limited"})))
  (check (string/has-prefix? "[firecrawl: rate limited]" (search "q")))
  (start {"providers" {"firecrawl" {"api_key" "fc-key"}}})
  (scripted :type engine-type :body (engine-body))
  (search "q")
  (check (= "Bearer fc-key" (header (first (called "/firecrawl")) "authorization")))
  (check (= 3 (length (calls))) "the floor still runs all three"))

(deftest "websearch: exa keyless request and blocks"
  (start keyless)
  (scripted :type engine-type
            :body (engine-body :exa (exa-sse (exa-blocks ["AP News" "https://apnews.com/" "Tariffs kicked in Saturday.\n...\nCanada said it would retaliate." "2026-02-24T00:00:00.000Z"]
                                                         ["BBC Home" "https://www.bbc.com/" "Carney calls the tariffs a miscalculation."]
                                                         ["Third" "https://third/" "x"]))))
  (def text (search "top news" :n 2))
  (def c (first (called "/exa")))
  (def b (body-json c))
  (check (= "/exa-mcp?tools=web_search_exa" (c :target)))
  (check (nil? (header c "x-api-key")))
  (check (has? (header c "accept") "text/event-stream"))
  (check (= "tools/call" (b "method")))
  (check (= "web_search_exa" (get-in b ["params" "name"])))
  (check (= "top news" (get-in b ["params" "arguments" "query"])))
  (check (= "top news" (get-in b ["params" "arguments" "objective"])))
  (check (= 10 (get-in b ["params" "arguments" "numResults"])))
  (check (= "1. AP News — Tariffs kicked in Saturday. Canada said it would retaliate. (2026-02-24)\n   https://apnews.com/\n\n2. BBC Home — Carney calls the tariffs a miscalculation.\n   https://www.bbc.com/"
            text))
  (scripted :type engine-type
            :body (engine-body :exa (exa-sse (json/encode {"results" [{"title" "J" "url" "https://j/" "text" "long text"
                                                                      "highlights" ["h1" "h2"]
                                                                      "publishedDate" "2026-03-01T00:00:00.000Z"}]}))))
  (check (has? (search "q") "1. J — h1 h2 (2026-03-01)\n   https://j/") "raw Exa JSON inside the tool text")
  (scripted :type engine-type
            :body (engine-body :ddg (ddg-page ["D" "https://d/" "d"])
                               :exa (json/encode {"jsonrpc" "2.0" "id" 1 "error" {"code" -32600 "message" "bad request"}})))
  (check (string/has-prefix? "[exa: bad request]" (search "q")))
  (scripted :type engine-type
            :body (engine-body :exa (json/encode {"result" {"isError" true "content" [{"type" "text" "text" "tool blew up"}]}})))
  (check (= "[exa: tool blew up]\n\nNo results for \"q\"." (search "q"))))

(deftest "websearch: the floor merges by consensus"
  (start keyless)
  (def floor (engine-body :ddg (ddg-page ["A" "https://a.example/page" "a from ddg"] ["B" "https://b.example/" "b"]
                                         ["C" "https://C.example/doc/" "c short"])
                          :firecrawl (firecrawl-body ["C" "https://c.example/doc" "c from firecrawl"]
                                                     ["B" "https://b.example" "b again"])
                          :exa (exa-sse (exa-blocks ["C" "https://c.example/doc?utm_source=x#top" "c from exa, the longer snippet" "2026-05-05T00:00:00.000Z"]
                                                    ["D" "https://d.example/" "d"] ["A" "https://a.example/page/" "a"]))))
  (scripted :type engine-type :body floor)
  (def text (search "q" :n 10))
  (check (= 3 (length (calls))))
  (check (deep= @["C" "A" "B" "D"]
                (seq [l :in (string/split "\n" text) :let [m (peg/match ~(* :d+ ". " (<- (some (if-not " " 1)))) l)] :when m] (m 0))))
  (check (has? text "C — c from exa, the longer snippet (2026-05-05)"))
  (check (has? text "\n   https://C.example/doc/") "the first spelling shown")
  (check (has? (search "q" :n 2) "2. A") "n caps the merge")
  (check (not (has? (search "q" :n 2) "3. ")))
  (search "q" :n 2 :provider "exa")
  (check (has? ((get (calls) (- (length (calls)) 3)) :target) "/exa") "naming exa asks it first"))

(deftest "websearch: no results and a bad query"
  (start keyless)
  (scripted :type engine-type :body (engine-body))
  (check (= "No results for \"q\"." (search "q")))
  (scripted :type engine-type :body (ddg-page))
  (check (has? (refusal |(search "")) "non-empty"))
  (check (empty? (calls)) "before any call"))

# ------------------------------------------------------------- the extractor

(defn extracted [html] (((cell-fn "extract-text") html) 0))
(defn extracted-title [html] (((cell-fn "extract-text") html) 1))
(defn shell? [html] (((cell-fn "extract-text") html) 2))

(deftest "websearch: extract prefers main, then article, then body"
  (check (= "inside main" (extracted "<html><body><nav>menu</nav><main><p>inside main</p></main><footer>f</footer></body></html>")))
  (check (= "the article" (extracted "<body><div>nav</div><ARTICLE class=x><p>the article</p></ARTICLE></body>")))
  (check (= "just body" (extracted "<html><head><title>t</title></head><body>just body</body></html>")))
  (check (= "bare text" (extracted "<p>bare text</p>"))))

(deftest "websearch: extract drops silent elements"
  (check (= "kept" (extracted "<html><head><title>T</title><meta x=y><style>p{color:red}</style></head><body><script>var a = 'script';</script><SCRIPT TYPE=\"module\">\ntwo\nlines\n</SCRIPT><noscript>enable js</noscript><svg><text>vector</text></svg><!-- a comment -->kept</body></html>"))))

(deftest "websearch: extract decodes entities and renders absolute links"
  (check (= "& < > \" ' © © &zzz;" (extracted "&amp; &lt; &gt; &quot; &#39; &nbsp; &#169; &#xA9; &zzz;")))
  (check (= "Doc (https://x/y)" (extracted "<a href=\"https://x/y\">Doc</a>")))
  (check (= "Rel" (extracted "<a href='/rel'>Rel</a>")))
  (check (= "M" (extracted "<a href=\"mailto:a@b\">M</a>")))
  (check (= "Bold link (http://h/)" (extracted "<a class=c href=http://h/ id=i><b>Bold</b> link</a>")))
  (check (= "before after" (extracted "before <a href=\"https://h/\"><img src=logo.png></a> after"))))

(deftest "websearch: extract block breaks, collapse, title, shell"
  (check (= "a\nb" (extracted "<p>a</p><p>b</p>")))
  (check (= "x\ny" (extracted "x<br>y")))
  (check (= "a b" (extracted "<table><tr><td>a</td><td>b</td></tr></table>")))
  (check (= "one\n\ntwo" (extracted "  one\n\n\n\n\n<p>two</p>   ")))
  (check (= "bellgone" (extracted "bell\x07gone")))
  (check (= "M." (extracted "<b>M</b>.")))
  (check (= "A & B" (extracted-title "<title> A &amp; B </title>body")))
  (check (= "Split" (extracted-title "<title\n  >Split</title\n  >body")))
  (check (nil? (extracted-title "<p>no title</p>")))
  (defn js-shell [chars scripts]
    (string "<html><body>" (string/repeat "x" chars) (string/repeat "<script src=a.js></script>" scripts)
            "<div id=app></div></body></html>"))
  (check (shell? (js-shell 300 4)))
  (check (not (shell? (js-shell 300 2))))
  (check (not (shell? (js-shell 800 6))))
  (check (= (string/repeat "x" 300) (extracted (js-shell 300 4)))))

# ------------------------------------------------------------- fetch

(defn js-shell [chars scripts]
  (string "<html><body>" (string/repeat "x" chars) (string/repeat "<script src=a.js></script>" scripts)
          "<div id=app></div></body></html>"))

(defn page-type [needle type]
  (fn [req] (if (string/find needle (req :target)) type "application/json")))

(defn with-chrome-loaded [f]
  (def saved (get-in cells/state [:cells "chrome"]))
  (put-in cells/state [:cells "chrome"] @{:status :loaded})
  (defer (put-in cells/state [:cells "chrome"] saved) (f)))

(deftest "websearch: fetch html answers title, url, text"
  (start)
  (scripted :type "text/html; charset=utf-8"
            :body "<html><head><title>Example Page</title></head><body><main><h1>Hello</h1><p>World <a href=\"https://x/\">X</a></p></main></body></html>")
  (def url (page "x"))
  (check (= (string "Example Page\n" url "\n\nHello\nWorld X (https://x/)") (fetch url)))
  (def c (first (calls)))
  (check (= "GET" (c :method)))
  (check (= "/e/x" (c :target)))
  (check (= (cell-fn "user-agent") (header c "user-agent")))
  (check (= "navigate" (header c "sec-fetch-mode")))
  (check (= "1" (header c "upgrade-insecure-requests")))
  (check (has? (header c "accept") "application/pdf"))
  (check (= 1 (length (calls)))))

(deftest "websearch: fetch honours config limits and the cap"
  (start {"fetch" {"max_bytes" 4096 "limit" 400}})
  (scripted :type "text/plain" :body (string/repeat "a" 900))
  (check (has? (fetch (page "t")) "Showing 0-400 of 900 chars") "limit from config")
  (scripted :type "text/html" :body (string "<html><body><p>the first bytes</p>" (string/repeat "<p>more</p>" 1000) "</body></html>"))
  (def text (fetch (page "big") :limit 7000))
  (check (has? text "the first bytes") "read to the cap")
  (check (string/has-suffix? "[cut at 4,096 bytes (fetch.max_bytes): the page is longer]" text) "and says so")
  (check (= 1 (length (calls))))
  (start)
  (scripted :status 404 :type "text/html" :body "nope")
  (check (= (string "HTTP 404 fetching " (page "missing")) (refusal |(fetch (page "missing")))))
  (check (= 1 (length (calls))) "no other reader asked"))

(deftest "websearch: fetch text is verbatim and sniffs; redirects are followed"
  (start)
  (scripted :type "text/plain" :body "keep <b>this</b> & that")
  (check (has? (fetch (page "plain")) (string "(text)\n" (page "plain") "\n\nkeep <b>this</b> & that")))
  (scripted :type "application/json" :body "{\"a\": 1}")
  (check (has? (fetch (page "json")) "{\"a\": 1}"))
  (scripted :type :none :body "<!DOCTYPE html><html><body><p>sniffed</p></body></html>")
  (check (has? (fetch (page "nocontenttype")) "\n\nsniffed"))
  (scripted :type :none :body "hello")
  (check (has? (fetch (page "nocontenttype2")) "\n\nhello"))
  (scripted :type "text/plain"
            :status (fn [req] (if (string/find "/e/moved" (req :target)) 301 200))
            :headers (fn [req] (if (string/find "/e/moved" (req :target)) {"location" "/e/landed"} {}))
            :body (fn [req] (if (string/find "/e/landed" (req :target)) "arrived" "")))
  (check (has? (fetch (page "moved")) "arrived") "a redirect is followed"))

(deftest "websearch: fetch escalates a gated page"
  (start)
  (scripted :type (page-type "/e/gated" "text/html")
            :status (by-path 200 "/e/gated" 403)
            :body (by-path "" "/e/gated" "forbidden" "/firecrawl" (scrape-body "# Gated\n\nthe page, rendered" :title "Gated Page")))
  (def url (page "gated"))
  (check (= (string "Gated Page\n" url "\n[http: HTTP 403; read by firecrawl]\n\n# Gated\n\nthe page, rendered") (fetch url)))
  (check (= 2 (length (calls))))
  (def scrape ((calls) 1))
  (check (= "POST" (scrape :method)))
  (check (= "/firecrawl/scrape" (scrape :path)))
  (check (nil? (header scrape "authorization")))
  (check (= url ((body-json scrape) "url")))
  (check (deep= @["markdown"] ((body-json scrape) "formats")))
  (scripted :type (page-type "/e/gated2" "text/html")
            :status (by-path 200 "/e/gated2" 403)
            :body (by-path "" "/e/gated2" "forbidden" "/firecrawl" (scrape-body "" :status 404)
                           "/exa" (exa-sse (string "# From Exa\nURL: " (page "gated2") "\nPublished: 2026-01-01\n\nthe exa text\nmore"))))
  (def url (page "gated2"))
  (check (= (string "From Exa\n" url "\n[http: HTTP 403]\n[firecrawl: HTTP 404 at the page; read by exa]\n\nthe exa text\nmore") (fetch url)))
  (def c ((calls) 2))
  (check (= "/exa-mcp?tools=web_fetch_exa" (c :target)))
  (check (= "web_fetch_exa" (get-in (body-json c) ["params" "name"])))
  (check (deep= @[url] (get-in (body-json c) ["params" "arguments" "urls"])))
  (check (= 60000 (get-in (body-json c) ["params" "arguments" "maxCharacters"])))
  (with-chrome-loaded
    (fn []
      (scripted :type (page-type "/e/gated3" "text/html")
                :status (by-path 500 "/e/gated3" 403)
                :body (by-path "down" "/e/gated3" "forbidden"))
      (def url (page "gated3"))
      (check (= (string "no reader could read " url ": http: HTTP 403; firecrawl: HTTP 500: down; exa: HTTP 500: down; the chrome cell reads it as a browser: (chrome/navigate url) then (chrome/snapshot)")
                (refusal |(fetch url)))))))

(deftest "websearch: fetch of a JavaScript shell escalates or keeps its text"
  (start)
  (scripted :type (page-type "/e/app" "text/html")
            :body (by-path "" "/e/app" (js-shell 300 4) "/firecrawl" (scrape-body "rendered text" :title "App")))
  (def url (page "app"))
  (check (= (string "App\n" url "\n[http: JavaScript-rendered, little text reached here; read by firecrawl]\n\nrendered text") (fetch url)))
  (scripted :type (page-type "/e/app2" "text/html")
            :status (by-path 200 "/firecrawl" 500 "/exa" 500)
            :body (by-path "down" "/e/app2" (js-shell 300 4)))
  (def text (fetch (page "app2")))
  (check (has? text (string "[http: JavaScript-rendered, little text reached here]\n[firecrawl: HTTP 500: down]\n[exa: HTTP 500: down]\n[the local reader's text is what there is]\n\n" (string/repeat "x" 300))))
  (check (not (has? text "jina")))
  (with-chrome-loaded
    (fn []
      (scripted :type (page-type "/e/app3" "text/html")
                :status (by-path 200 "/firecrawl" 500 "/exa" 500)
                :body (by-path "down" "/e/app3" (js-shell 300 4)))
      (check (has? (fetch (page "app3")) "[the local reader's text is what there is; the chrome cell reads it as a browser: (chrome/navigate url) then (chrome/snapshot)]")))))

(deftest "websearch: fetch converts a PDF or escalates"
  (start)
  (def conv (cell-var "pdf-converter"))
  (def real (get-in conv [:ref 0]))
  # A converter that prints the file: cat, on Windows (no cat there) janet.
  (put-in conv [:ref 0] (fn [path] (if util/windows?
                                     [(dyn :executable) "-e" (string/format "(prin (slurp %j))" path)]
                                     ["cat" path])))
  (scripted :type "application/pdf" :body "%PDF-1.4 hello pdf text")
  (def text (fetch (page "paper.pdf")))
  (check (string/has-prefix? (string "(pdf)\n" (page "paper.pdf") "\n\n") text))
  (check (has? text "hello pdf text"))
  (check (= 1 (length (calls))))
  (scripted :type "application/octet-stream" :body "%PDF-1.4 sniffed pdf")
  (check (has? (fetch (page "blob")) "sniffed pdf"))
  (put-in conv [:ref 0] (fn [path] nil))
  (scripted :type (page-type "/e/none.pdf" "application/pdf")
            :body (by-path "" "/e/none.pdf" "%PDF-1.4 x" "/firecrawl" (scrape-body "the paper, parsed" :title "Paper")))
  (check (= (string "Paper\n" (page "none.pdf") "\n[http: a PDF, no PDF converter on this box (poppler's pdftotext, or python's pypdf); read by firecrawl]\n\nthe paper, parsed")
            (fetch (page "none.pdf"))))
  (put-in conv [:ref 0] (fn [path] ["true"]))
  (scripted :type (page-type "/e/empty.pdf" "application/pdf")
            :status (by-path 200 "/firecrawl" 500 "/exa" 500)
            :body (by-path "down" "/e/empty.pdf" "%PDF-1.4 x"))
  (check (has? (refusal |(fetch (page "empty.pdf")))
               "http: a PDF, true produced no text; firecrawl: HTTP 500: down; exa: HTTP 500: down"))
  (put-in conv [:ref 0] real))

(deftest "websearch: fetch sends a document to firecrawl"
  (start)
  (def docx "application/vnd.openxmlformats-officedocument.wordprocessingml.document")
  (scripted :type (page-type "/e/report.docx" docx)
            :body (by-path "" "/e/report.docx" "PK..." "/firecrawl" (scrape-body "the report" :title "Report")))
  (check (= (string "Report\n" (page "report.docx") "\n[http: " docx ", not text; read by firecrawl]\n\nthe report")
            (fetch (page "report.docx"))))
  (scripted :type (page-type "/e/img.png" "image/png")
            :status (by-path 200 "/firecrawl" 500 "/exa" 500)
            :body (by-path "down" "/e/img.png" "PNG..."))
  (check (has? (refusal |(fetch (page "img.png"))) "http: image/png, not text; firecrawl: HTTP 500: down; exa: HTTP 500: down")))

(deftest "websearch: named readers read alone"
  (start)
  (scripted :body (scrape-body "scraped alone" :title "Alone"))
  (check (= "Alone\nhttps://e/x\n\nscraped alone" (fetch "https://e/x" :reader "firecrawl")))
  (check (= 1 (length (calls))))
  (check (has? ((first (calls)) :target) "/firecrawl"))
  (scripted :type "text/event-stream" :body (exa-sse "# Exa Alone\nURL: https://e/y\n\nexa alone"))
  (check (= "Exa Alone\nhttps://e/y\n\nexa alone" (fetch "https://e/y" :reader "exa")))
  (check (= 1 (length (calls))))
  (scripted :status 500 :body "down")
  (check (= "no reader could read https://e/z: firecrawl: HTTP 500: down" (refusal |(fetch "https://e/z" :reader "firecrawl"))))
  (start {"providers" {"firecrawl" {"api_key" "fc-key"}}})
  (scripted :body (scrape-body "keyed"))
  (fetch "https://e/k" :reader "firecrawl")
  (check (= "Bearer fc-key" (header (first (calls)) "authorization"))))

(deftest "websearch: fetch rejects what it cannot fetch"
  (start)
  (scripted :type "text/plain" :body "x")
  (check (refusal |(fetch "ftp://e/x")))
  (check (refusal |(fetch "file:///etc/passwd")))
  (check (refusal |(fetch 42)))
  (check (refusal |(fetch "https://e/x" :reader "curl")))
  (check (refusal |(fetch "https://e/x" :offset -1)))
  (check (empty? (calls)) "nothing reached the network"))

(deftest "websearch: fetch slices from the cache"
  (start)
  (scripted :type "text/plain" :body (string/repeat "z" 900))
  (def url (page "long"))
  (def a (fetch url :limit 300))
  (def b (fetch url :limit 300 :offset 300))
  (def c (fetch url :limit 300 :offset 600))
  (check (= 1 (length (calls))) "one download for three slices")
  (check (string/has-suffix? (string "Showing 0-300 of 900 chars; (web/fetch \"" url "\" :offset 300) for the next slice") a))
  (check (string/has-suffix? (string "(web/fetch \"" url "\" :offset 600) for the next slice") b))
  (check (not (has? c "Showing")))
  (check (= 300 (length (filter |(= $ (chr "z")) c))))
  (check (has? (refusal |(fetch url :offset 900)) "past the end"))
  (def d (fetch url :limit 20000))
  (check (and (not (has? d "Showing")) (= 900 (length (filter |(= $ (chr "z")) d)))))
  (check (= 1 (length (calls))) "still cached")
  (scripted :type "text/plain" :body (string/repeat "y" 9000))
  (check (has? (fetch (page "huge") :limit 20000) "Showing 0-7000 of 9,000 chars")))

(deftest "websearch: the fetch cache expires and evicts"
  (start)
  (scripted :type "text/plain" :body "page")
  (fetch (page "0"))
  (put (first (cell-fn "pages")) :fetched-at (- (os/time) 3601))
  (fetch (page "0"))
  (check (= 2 (length (calls))) "an expired entry is fetched again")
  (for i 1 65 (fetch (page (string i))))
  (check (= 64 (length (cell-fn "pages"))) "capacity holds 64")
  (def before (length (calls)))
  (fetch (page "0"))
  (check (= (inc before) (length (calls))) "the oldest was evicted"))

(deftest "websearch: the jina reader"
  (start)
  (scripted :type "text/markdown" :body "Title: Jina Title\nURL Source: https://e/j\n\nMarkdown Content:\n# hi\nbody text")
  (def url (page "j"))
  (def text (fetch url :reader "jina"))
  (check (= (string "/jina/" url) ((first (calls)) :target)))
  (check (= "text/markdown" (header (first (calls)) "accept")))
  (check (nil? (header (first (calls)) "sec-fetch-mode")))
  (check (= (string "Jina Title\n" url "\n\n# hi\nbody text") text))
  (fetch url)
  (check (= 2 (length (calls))) "separate cache entries")
  (start {"fetch" {"reader" "jina"}})
  (scripted :type "text/plain" :body "no marker here")
  (def text (fetch (page "k")))
  (check (string/has-prefix? "/jina/" ((first (calls)) :target)))
  (check (has? text (string "(untitled)\n" (page "k") "\n\nno marker here"))))

(deftest "websearch: canonical urls and browser headers"
  (def canon (cell-fn "canonical-url"))
  (check (= (canon "https://A.Example/doc/") (canon "http://a.example/doc")))
  (check (= (canon "https://a.example/doc?utm_source=x&id=2#top") (canon "https://a.example/doc?id=2")))
  (check (not= (canon "https://a.example/doc?id=2") (canon "https://a.example/doc?id=3")))
  (check (= "not a url" (canon "not a url")))
  (def hs (tabseq [[k v] :in ((cell-fn "browser-headers") "text/html" [["referer" "https://r/"]])] k v))
  (check (= (cell-fn "user-agent") (hs "user-agent")))
  (check (= "text/html" (hs "accept")))
  (check (= "document" (hs "sec-fetch-dest")))
  (check (= "https://r/" (hs "referer"))))

(deftest "websearch: eval reaches both verbs; a failure is a WEBSEARCH-ERROR"
  (start)
  (scripted :type "text/plain" :body "from eval")
  (def [out] (exec/run @{"form" (string "(web/fetch \"" (page "ev") "\")")} :session-id "s-web" :cwd home))
  (check (has? out "from eval"))
  (def [out] (exec/run @{"form" "(web/fetch \"ftp://x\")"} :session-id "s-web" :cwd home))
  (check (has? out "WEBSEARCH-ERROR: only http(s) URLs are fetched") "the error contract")
  (cells/unload-cell "websearch")
  (def [out] (exec/run @{"form" "(web/search \"q\")"} :session-id "s-web" :cwd home))
  (check (has? out "the websearch cell is not running") "a stopped cell says so"))

((server :stop))
(finish)
