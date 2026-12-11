# websearch -- the web as two functions called through eval:
# (web/search "query" :n 5 :provider "brave") and (web/fetch url :offset 0 :limit 6000 :reader "http").
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's tools/nodecode-websearch (MIT, nodecode-ai/cells
# at f4d1cbf), itself pi-web-access reduced to its core.  It registers no tool:
# while the cell runs, (help :web) answers the primer, every session's harness
# names the two calls, and both are bound in the eval environment.
#
# Search: a provider with a key (brave, exa, tavily, deepseek) answers alone,
# the named one first; one that fails or answers nothing advances to the next
# keyed one.  With no keyed answer the PUBLIC FLOOR runs: DuckDuckGo's HTML
# endpoint, Firecrawl's keyless search and Exa's keyless MCP endpoint, every
# one asked, their hits merged on a canonical url and ranked by consensus,
# then best rank.  arXiv answers papers, only when named.  An engine that
# fails is a [note] above the results; only every engine failing is an error.
#
# Fetch: four readers and a chain.  `http' reads the page here (HTML to text
# with its links kept, a PDF through pdftotext or pypdf, other text verbatim,
# a page past fetch.max_bytes read to the cap); what it cannot read goes to
# Firecrawl's scrape, then Exa's web_fetch_exa, each failure a [note] under
# the url.  `jina' (r.jina.ai) reads only when named.  The extracted page is
# cached for an hour, so (web/fetch url :offset N) slices without a second
# download.
#
# Config, a top-level key:
#   "websearch": {"provider": "brave",
#                 "providers": {"brave": {"api_key": "..."}, "exa": {...}, "tavily": {...},
#                               "deepseek": {...}, "firecrawl": {...}},
#                 "max_results": 5,
#                 "fetch": {"max_bytes": 5242880, "limit": 6000, "reader": "http"}}
# Keys are redacted from every text the model sees.  Failures read
# "WEBSEARCH-ERROR: <detail>".

# ------------------------------------------------------------- constants

(def provider-names ["brave" "exa" "tavily" "deepseek" "duckduckgo" "firecrawl" "arxiv"])
(def keyed-providers ["brave" "exa" "tavily" "deepseek"])
(def floor-engines ["duckduckgo" "firecrawl" "exa"])
(def named-keyless ["arxiv"])
(def floor-window 10)
(def search-limit 3000)
(def snippet-limit 160)
(def title-limit 90)
(def deepseek-model "deepseek-v4-flash")
(def deepseek-answer-limit 800)

(def page-capacity 64)
(def limit-floor 200)
(def jina-marker "Markdown Content:")
(def readers ["http" "firecrawl" "exa" "jina"])
(def chain ["http" "firecrawl" "exa"])
(def hosted-characters 60000)
(def pdf-max-bytes 33554432)

(def user-agent
  "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36 nodecode-websearch")

(def browser-header-set
  [["accept-language" "en-US,en;q=0.9"] ["sec-fetch-dest" "document"] ["sec-fetch-mode" "navigate"]
   ["sec-fetch-site" "none"] ["sec-fetch-user" "?1"] ["sec-ch-ua-mobile" "?0"]
   ["upgrade-insecure-requests" "1"]])

(def endpoints
  "Where each engine and reader answers. Tests point these at a local server."
  @{"brave" "https://api.search.brave.com/res/v1/web/search"
    "exa" "https://api.exa.ai/answer"
    "tavily" "https://api.tavily.com/search"
    "deepseek" "https://api.deepseek.com/anthropic/v1/messages"
    "duckduckgo" "https://html.duckduckgo.com/html/"
    "firecrawl" "https://api.firecrawl.dev/v2/search"
    "firecrawl-scrape" "https://api.firecrawl.dev/v2/scrape"
    "exa-mcp" "https://mcp.exa.ai/mcp"
    "arxiv" "https://export.arxiv.org/api/query"
    "jina" "https://r.jina.ai/"})

# ------------------------------------------------------------- text helpers

(defn- cont? [b] (= 0x80 (band b 0xC0)))

(defn ulen "Characters (UTF-8 code points) in S." [s]
  (var n 0) (each b s (unless (cont? b) (++ n))) n)

(defn- byte-at [s k]
  (def len (length s))
  (var i 0) (var n 0)
  (while (and (< i len) (< n k))
    (++ i)
    (while (and (< i len) (cont? (s i))) (++ i))
    (++ n))
  i)

(defn uslice "S from character START to END." [s start &opt end]
  (def a (byte-at s start))
  (string/slice s a (if end (+ a (byte-at (string/slice s a) (- end start))) (length s))))

(defn commas "N with its thousands grouped: 5,242,880." [n]
  (def s (string (math/floor n)))
  (def out @"")
  (eachp [i c] s
    (when (and (pos? i) (zero? (% (- (length s) i) 3))) (buffer/push out ","))
    (buffer/push-byte out c))
  (string out))

(defn quoted "S as a string literal." [s]
  (string "\"" (string/replace-all "\"" "\\\"" (string/replace-all "\\" "\\\\" s)) "\""))

(defn one-line
  "VALUE as one line: blank runs collapsed to one space, trimmed; with CAP a
  longer line is cut to CAP - 1 characters and ELLIPSIS."
  [v &named cap ellipsis]
  (def text (cond (nil? v) "" (bytes? v) v (string v)))
  (def out @"")
  (var blank false)
  (each b text
    (if (index-of b [32 9 10 13 12])
      (when (pos? (length out)) (set blank true))
      (do (when blank (buffer/push-byte out 32) (set blank false))
        (buffer/push-byte out b))))
  (def s (string out))
  (if (and cap (> (ulen s) cap)) (string (uslice s 0 (dec cap)) (or ellipsis "...")) s))

(defn clip
  "TEXT cut to LIMIT characters when longer, then ELLIPSIS -- or with
  DISCLOSE a line counting the cut."
  [text limit &named ellipsis disclose]
  (def n (ulen text))
  (if (and limit (> n limit))
    (if disclose
      (string (uslice text 0 limit) "\n... [truncated " (commas (- n limit)) " chars"
              (if (string? disclose) (string "; " disclose) "") "]")
      (string (uslice text 0 limit) (or ellipsis "...")))
    text))

(defn- utf8 [cp]
  (cond
    (< cp 0x80) (string/from-bytes cp)
    (< cp 0x800) (string/from-bytes (bor 0xC0 (brshift cp 6)) (bor 0x80 (band cp 0x3F)))
    (< cp 0x10000) (string/from-bytes (bor 0xE0 (brshift cp 12)) (bor 0x80 (band (brshift cp 6) 0x3F))
                                      (bor 0x80 (band cp 0x3F)))
    (string/from-bytes (bor 0xF0 (brshift cp 18)) (bor 0x80 (band (brshift cp 12) 0x3F))
                       (bor 0x80 (band (brshift cp 6) 0x3F)) (bor 0x80 (band cp 0x3F)))))

(defn url-encode "S percent-encoded, every byte but the unreserved ones." [s]
  (def out @"")
  (each b (string s)
    (if (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (index-of b [45 46 95 126]))
      (buffer/push-byte out b)
      (buffer/push out (string/format "%%%02X" b))))
  (string out))

(defn url-decode "S with its %XX escapes decoded." [s]
  (def out @"")
  (var i 0)
  (while (< i (length s))
    (def b (s i))
    (def code (and (= b 37) (<= (+ i 3) (length s)) (scan-number (string/slice s (inc i) (+ i 3)) 16)))
    (if code (do (buffer/push-byte out code) (+= i 3)) (do (buffer/push-byte out b) (++ i))))
  (string out))

(def- named-entities
  {"amp" "&" "lt" "<" "gt" ">" "quot" "\"" "apos" "'" "nbsp" " " "copy" "©" "reg" "®"
   "ndash" "–" "mdash" "—" "hellip" "…" "lsquo" "‘" "rsquo" "’" "ldquo" "“" "rdquo" "”"
   "laquo" "«" "raquo" "»" "middot" "·" "bull" "•" "trade" "™"})

(def- entity-peg
  (peg/compile ~(* (+ (* "#x" (constant :hex) (<- (some :h)))
                      (* "#" (constant :dec) (<- (some :d)))
                      (* (constant :name) (<- (some :a))))
                   ";" ($))))

(defn decode-entities
  "TEXT with the common named and every numeric entity decoded; an unknown
  name survives as written."
  [text]
  (def out @"")
  (var i 0)
  (def n (length text))
  (while (< i n)
    (def j (string/find "&" text i))
    (if (nil? j)
      (do (buffer/push out (string/slice text i)) (set i n))
      (do
        (buffer/push out (string/slice text i j))
        (def m (peg/match entity-peg text (inc j)))
        (if (nil? m)
          (do (buffer/push out "&") (set i (inc j)))
          (let [[kind v end] m
                rep (case kind
                      :name (named-entities (string/ascii-lower v))
                      (let [code (if (> (length v) 8) nil (scan-number v (if (= kind :hex) 16 10)))]
                        (when (and code (< 0 code 0x110000)) (utf8 code))))]
            (buffer/push out (or rep (string/slice text j end)))
            (set i end))))))
  (string out))

(defn strip-controls
  "TEXT trimmed (newline, return, space) and without C0 controls other than
  newline and tab."
  [text]
  (def t (string/trim (string text) "\n\r "))
  (def out @"")
  (each b t (unless (and (< b 32) (not= b 9) (not= b 10)) (buffer/push-byte out b)))
  (string out))

# ------------------------------------------------------------- the extractor

(defn- word? [b] (and b (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (= b 95))))
(defn- space? [b] (and b (index-of b [32 9 10 13 12 11])))

(defn- name-at
  "[name end] when LOW spells one of NAMES at I followed by a word boundary."
  [low i names]
  (var hit nil)
  (each nm names
    (when (and (nil? hit)
               (= nm (string/slice low i (min (length low) (+ i (length nm)))))
               (not (word? (get low (+ i (length nm))))))
      (set hit [nm (+ i (length nm))])))
  hit)

(defn- word-at "[word end]: the run of word characters in LOW at I." [low i]
  (var k i)
  (while (word? (get low k)) (++ k))
  [(string/slice low i k) k])

(defn- closer
  "[start end] of the first </NAME\\s*> in LOW at or after I, or nil."
  [low name i]
  (def pat (string "</" name))
  (var at (string/find pat low i))
  (var res nil)
  (while (and at (nil? res))
    (var k (+ at (length pat)))
    (while (space? (get low k)) (++ k))
    (if (= 62 (get low k)) (set res [at (inc k)]) (set at (string/find pat low (inc at)))))
  res)

(defn- rewrite
  "TEXT with every match MATCHER finds at a byte AT replaced: (MATCHER text
  low j) answers [end replacement] or nil, left to right like a regex."
  [text at matcher]
  (def low (string/ascii-lower text))
  (def out @"")
  (var i 0)
  (def n (length text))
  (while (< i n)
    (def j (string/find at text i))
    (if (nil? j)
      (do (buffer/push out (string/slice text i)) (set i n))
      (do
        (buffer/push out (string/slice text i j))
        (if-let [[end rep] (matcher text low j)]
          (do (buffer/push out rep) (set i end))
          (do (buffer/push out (string/slice text j (inc j))) (set i (inc j)))))))
  (string out))

(defn replace-tags "TEXT with every tag replaced by REP." [text rep]
  (rewrite text "<" (fn [t low j]
                      (when (and (< (inc j) (length t)) (not= 62 (t (inc j))))
                        (when-let [gt (string/find ">" t (inc j))] [(inc gt) rep])))))

(def- silent ["script" "style" "noscript" "svg" "head"])
(def- block-closers ["p" "div" "li" "h1" "h2" "h3" "h4" "h5" "h6" "tr" "blockquote" "section"
                     "pre" "table" "ul" "ol" "dd" "dt"])
(def- inline-tags ["a" "b" "i" "u" "s" "em" "strong" "span" "code" "small" "sup" "sub" "abbr"
                   "cite" "q" "mark" "time" "label" "font" "wbr"])

(defn- element-inner
  "[open-start inner-start inner-end close-end] of the first <TAG\\b[^>]*>(.*?)</TAG\\s*> in LOW."
  [low tag]
  (var at (string/find (string "<" tag) low))
  (var res nil)
  (while (and at (nil? res))
    (if-let [[_ after] (name-at low (inc at) [tag])
             gt (string/find ">" low after)
             c (closer low tag (inc gt))]
      (set res [at (inc gt) (c 0) (c 1)])
      (set at (string/find (string "<" tag) low (inc at)))))
  res)

(defn- link-match [t low j]
  (when-let [[_ after] (name-at low (inc j) ["a"])
             gt (string/find ">" low after)]
    (var h (string/find "href" low after))
    (var res nil)
    (while (and h (< h gt) (nil? res))
      (unless (word? (get low (dec h)))
        (var k (+ h 4))
        (while (space? (get low k)) (++ k))
        (when (= 61 (get low k))
          (++ k)
          (while (space? (get low k)) (++ k))
          (when (index-of (get low k) [34 39]) (++ k))
          (def scheme (cond (= "https://" (string/slice low k (min (length low) (+ k 8)))) 8
                            (= "http://" (string/slice low k (min (length low) (+ k 7)))) 7))
          (when scheme
            (var e (+ k scheme))
            (while (and (< e (length low)) (not (index-of (low e) [34 39 32 9 10 13 12 11 62]))) (++ e))
            (when (> e (+ k scheme))
              (when-let [c (closer low "a" (inc gt))]
                (def label (one-line (replace-tags (string/slice t (inc gt) (c 0)) " ")))
                (set res [(c 1) (if (empty? label) "" (string label " (" (string/slice t k e) ")"))]))))))
      (set h (string/find "href" low (inc h))))
    res))

(defn- collapse [text]
  (def spaced @"")
  (var run false)
  (each b text
    (if (index-of b [32 9])
      (set run true)
      (do (when run (buffer/push spaced " ") (set run false)) (buffer/push-byte spaced b))))
  (when run (buffer/push spaced " "))
  (def ls (string/split "\n" (string spaced)))
  (def n (length ls))
  (def joined (string/join (seq [[i l] :pairs ls]
                             (let [l (if (< i (dec n)) (string/trimr l " \t") l)]
                               (if (pos? i) (string/triml l " \t") l)))
                           "\n"))
  (def out @"")
  (var nl 0)
  (each b joined
    (if (= b 10) (++ nl)
      (do (buffer/push out (if (>= nl 2) "\n\n" (if (= nl 1) "\n" ""))) (set nl 0) (buffer/push-byte out b))))
  (buffer/push out (if (>= nl 2) "\n\n" (if (= nl 1) "\n" "")))
  (string/trim (string out)))

(defn extract-text
  "Readable text of HTML: [text title shell?]. TITLE is nil when the page has
  none; SHELL? is true for a JavaScript-rendered shell -- under 500 chars of
  text with more than three scripts."
  [html]
  (def html (string html))
  (def low (string/ascii-lower html))
  (var title nil)
  (var at (string/find "<title" low))
  (var done false)
  (while (and at (not done))
    (def gt (string/find ">" low at))
    (def c (and gt (closer low "title" (inc gt))))
    (if c
      (let [clean (one-line (decode-entities (replace-tags (string/slice html (inc gt) (c 0)) " ")))]
        (set done true)
        (unless (empty? clean) (set title clean)))
      (set at (string/find "<title" low (inc at)))))
  (var scripts 0)
  (var s (string/find "<script" low))
  (while s
    (unless (word? (get low (+ s 7))) (++ scripts))
    (set s (string/find "<script" low (inc s))))
  (var text (rewrite html "<" (fn [t low j]
                                (when (= "<!--" (string/slice low j (min (length low) (+ j 4))))
                                  (when-let [e (string/find "-->" low (+ j 4))] [(+ e 3) ""])))))
  (set text (rewrite text "<" (fn [t low j]
                                (when-let [[nm after] (name-at low (inc j) silent)
                                           gt (string/find ">" low after)
                                           c (closer low nm (inc gt))]
                                  [(c 1) ""]))))
  (let [low (string/ascii-lower text)]
    (var scope nil)
    (each tag ["main" "article" "body"]
      (unless scope
        (when-let [[_ a b _] (element-inner low tag)] (set scope (string/slice text a b)))))
    (when scope (set text scope)))
  (set text (rewrite text "<" link-match))
  (set text (rewrite text "<" (fn [t low j]
                                (if (= "br" (string/slice low (inc j) (min (length low) (+ j 3))))
                                  (do (var k (+ j 3))
                                    (while (space? (get low k)) (++ k))
                                    (when (= 47 (get low k)) (++ k))
                                    (when (= 62 (get low k)) [(inc k) "\n"]))
                                  (when (= 47 (get low (inc j)))
                                    (var k (+ j 2))
                                    (while (let [b (get low k)] (and b (or (<= 97 b 122) (<= 48 b 57)))) (++ k))
                                    (def nm (string/slice low (+ j 2) k))
                                    (while (space? (get low k)) (++ k))
                                    (when (and (= 62 (get low k)) (index-of nm block-closers)) [(inc k) "\n"]))))))
  (set text (rewrite text "<" (fn [t low j]
                                (var k (inc j))
                                (when (= 47 (get low k)) (++ k))
                                (def [nm e] (word-at low k))
                                (when (index-of nm inline-tags)
                                  (when-let [gt (string/find ">" low e)] [(inc gt) ""])))))
  (set text (replace-tags text " "))
  (set text (collapse (strip-controls (decode-entities text))))
  [text title (and (< (ulen text) 500) (> scripts 3))])

# ------------------------------------------------------------- settings

(var settings nil)

(defn- config-error [& parts] (error (string "websearch: " ;parts)))

(defn read-settings
  "The settings the cell runs on, from the websearch section CFG; a bad value
  refuses the start."
  [cfg]
  (def cfg (or cfg {}))
  (def providers (get cfg "providers"))
  (when (and (not (nil? providers)) (not (dictionary? providers)))
    (config-error "providers must be an object, got " (string/format "%j" providers)))
  (def keys @[])
  (each name provider-names
    (def entry (get (or providers {}) name))
    (def key (when (dictionary? entry) (entry "api_key")))
    (when (and (not (nil? key)) (not (string? key)))
      (config-error "providers." name ".api_key must be a string"))
    (when (and (string? key) (not (empty? (string/trim key)))) (array/push keys [name (string/trim key)])))
  (def chosen (get cfg "provider"))
  (when (and (not (nil? chosen)) (not (index-of chosen provider-names)))
    (config-error "provider must be one of " (string/join provider-names ", ") ", got " (string/format "%j" chosen)))
  (when (and chosen (not (find |(= chosen ($ 0)) keys)) (not (index-of chosen [;floor-engines ;named-keyless])))
    (config-error "provider " chosen " has no key: set providers." chosen ".api_key"))
  (def max-results (get cfg "max_results" 5))
  (unless (and (int? max-results) (>= max-results 1))
    (config-error "max_results must be an integer of at least 1, got " (string/format "%j" max-results)))
  (def fetch (get cfg "fetch"))
  (when (and (not (nil? fetch)) (not (dictionary? fetch)))
    (config-error "fetch must be an object"))
  (def fetch (or fetch {}))
  (defn integer [k dflt lo]
    (def v (get fetch k dflt))
    (unless (and (int? v) (>= v lo)) (config-error "fetch." k " must be an integer of at least " lo ", got " (string/format "%j" v)))
    v)
  (def reader (get fetch "reader" "http"))
  (unless (index-of reader readers)
    (config-error "fetch.reader must be one of " (string/join readers ", ") ", got " (string/format "%j" reader)))
  @{:provider (or chosen (get-in keys [0 0]) "duckduckgo")
    :max-results max-results
    :keys keys
    :max-bytes (integer "max_bytes" 5242880 1024)
    :limit (integer "limit" 6000 limit-floor)
    :reader reader})

(defn- key-of [name] (when settings (get (find |(= name ($ 0)) (settings :keys)) 1)))

(defn provider-key
  "The api key configured for search engine NAME -- websearch.providers.NAME.api_key
  -- while the cell runs, else nil. For a search request to that engine, never a
  model call."
  [name]
  (when (string? name) (key-of name)))

(defn redact "TEXT with every configured api key replaced by [redacted]." [text]
  (var t (string text))
  (when settings
    (each [_ k] (settings :keys) (unless (empty? k) (set t (string/replace-all k "[redacted]" t)))))
  t)

(defn- fail [& parts] (error (string ;parts)))

(defn- error-text [e]
  (cond (bytes? e) (string e)
        (and (dictionary? e) (e :unreadable)) (e :unreadable)
        (and (dictionary? e) (e :provider-error)) (e :provider-error)
        (string/format "%q" e)))

(defn- guarded
  "F's value; any failure is a WEBSEARCH-ERROR whose text went through REDACT.
  A cancel passes untouched."
  [f]
  (try (f)
    ([e fib]
      (if (= e registry/cancel-signal) (propagate e fib)
        (error (string "WEBSEARCH-ERROR: " (redact (error-text e))))))))

(defn- running-settings []
  (or settings (fail "the websearch cell is not running")))

# ------------------------------------------------------------- http

(defn browser-headers
  "The header pairs a page-shaped request carries: the browser user-agent,
  ACCEPT, the fetch-metadata set, then MORE."
  [accept &opt more]
  [["user-agent" user-agent] ["accept" accept] ;browser-header-set ;(or more [])])

(defn- resolve-url [base loc]
  (cond
    (string/find "://" loc) loc
    (string/has-prefix? "//" loc) (string (first (string/split "//" base)) loc)
    (let [i (string/find "://" base)
          slash (string/find "/" base (+ i 3))
          origin (if slash (string/slice base 0 slash) base)]
      (if (string/has-prefix? "/" loc) (string origin loc)
        (let [path (if slash (string/slice base slash) "/")
              dir (string/slice path 0 (inc (last (seq [[k b] :pairs path :when (= b 47)] k))))]
          (string origin dir loc))))))

(defn- http-call*
  "The cell's one network call => [body status headers truncated]. A 4xx or
  5xx is a value; only transport failure raises. MAX-BYTES (or a function of
  the response headers answering it) caps the body read; redirects are
  followed."
  [method url &named headers content timeout max-bytes]
  (def hs @{"accept-encoding" "identity"})
  (each [k v] (or headers []) (put hs (string/ascii-lower k) v))
  (defn go []
    (var u url)
    (var m method)
    (var body content)
    (var hops 0)
    (var out nil)
    (while (nil? out)
      (def resp (http/open @{:method m :url u :headers hs :body body}))
      (defer ((resp :close))
        (def status (resp :status))
        (def loc (get-in resp [:headers "location"]))
        (if (and loc (index-of status [301 302 303 307 308]) (< hops 5))
          (do (++ hops)
            (set u (resolve-url u loc))
            (when (or (= status 303) (and (index-of status [301 302]) (not= m "GET")))
              (set m "GET") (set body nil) (put hs "content-type" nil)))
          (let [cap (if (function? max-bytes) (max-bytes (resp :headers)) max-bytes)
                buf @""]
            (var truncated false)
            (var going true)
            (while going
              (def piece ((resp :next)))
              (if (nil? piece) (set going false)
                (do (buffer/push buf piece)
                  (when (and cap (> (length buf) cap))
                    (buffer/popn buf (- (length buf) cap))
                    (set truncated true)
                    (set going false)))))
            (set out [(string buf) status (resp :headers) truncated])))))
    out)
  (ev/with-deadline (or timeout 30) (go)))

(var http-call
  "The one network seam, (http-call method url :headers :content :timeout
  :max-bytes) => [body status headers truncated]; a test may set it."
  http-call*)

(defn- http-text
  "HTTP's answer as text; anything but a 200 fails naming the status and the
  opening of what came back. A dictionary CONTENT goes as its JSON."
  [method url &named headers content timeout]
  (def [body status] (http-call method url :headers headers :timeout timeout
                                :content (if (dictionary? content) (json/encode content) content)))
  (unless (= status 200)
    (fail "HTTP " status ": " (clip (one-line body) 300 :disclose true)))
  body)

(defn- decode-json [text]
  (try (json/decode text) ([_] (fail "answered with something that is not JSON"))))

(defn- json-headers [&opt key]
  [["accept" "application/json"] ["content-type" "application/json"]
   ;(if key [["authorization" (string "Bearer " key)]] [])])

(defn- text-of "V when it is a non-empty string." [v] (when (and (string? v) (not (empty? v))) v))
(defn- str-of "V when it is a string." [v] (when (string? v) v))

# ------------------------------------------------------------- hits

(def- iso-peg (peg/compile ~(* :d :d :d :d "-" :d :d "-" :d :d)))

(defn iso-date "VALUE's leading YYYY-MM-DD, or nil." [v]
  (when (and (string? v) (peg/match iso-peg v)) (string/slice v 0 10)))

(defn make-row
  "A hit from raw provider fields, clipped to the render's limits; nil without a url."
  [title url snippet date]
  (when (and (string? url) (not (empty? url)))
    @{:title (clip (one-line (if (= "" (one-line title)) url title)) title-limit :ellipsis "…")
      :url url
      :snippet (clip (one-line snippet) snippet-limit :ellipsis "…")
      :date (iso-date date)}))

(defn- first-hits [n rows]
  (def hits (filter identity rows))
  (array/slice hits 0 (min n (length hits))))

(defn- rows-of [object path title-key url-key snippet-key date-key n]
  (def rows (get-in object path))
  (first-hits n (seq [row :in (if (indexed? rows) rows [])]
                  (when (dictionary? row)
                    (make-row (text-of (row title-key)) (text-of (row url-key))
                              (str-of (row snippet-key)) (text-of (row date-key)))))))

# ------------------------------------------------------------- the JSON APIs

(defn- api-search
  "PROVIDER's one request, with KEY when there is one => [answer hits]."
  [provider key query n]
  (def [method url headers content path snippet date]
    (case provider
      "brave" ["GET" (string (endpoints "brave") "?q=" (url-encode query) "&count=" n)
               [["accept" "application/json"] ["x-subscription-token" key]]
               nil ["web" "results"] "description" "page_age"]
      "exa" ["POST" (endpoints "exa") [;(json-headers) ["x-api-key" key]]
             @{"query" query} ["citations"] "text" "publishedDate"]
      "firecrawl" ["POST" (endpoints "firecrawl") (json-headers key)
                   @{"query" query "limit" n "sources" [@{"type" "web"}]}
                   ["data" "web"] "description" "date"]
      ["POST" (endpoints "tavily") (json-headers key)
       @{"query" query "max_results" n "include_answer" "basic"} ["results"] "content" "published_date"]))
  (def object (decode-json (http-text method url :headers headers :content content :timeout 30)))
  (unless (dictionary? object) (fail "answered with something that is not JSON"))
  (when (and (= provider "firecrawl") (not= true (object "success")))
    (when-let [why (text-of (object "error"))] (fail why)))
  [(when (not= provider "brave") (text-of (object "answer")))
   (rows-of object path "title" "url" snippet date n)])

# ------------------------------------------------------------- deepseek

(defn deepseek-prompt [query]
  (string "Search the web for: " query "\n\nThen answer from the search results only, in this shape and nothing else:\nANSWER: the answer in at most three sentences\nthen one line per result that bears on the search, most relevant first, each line one JSON object: {\"url\": the result's url exactly as the search returned it, \"summary\": one sentence on what the page says, \"date\": its publication date as YYYY-MM-DD, or \"\"}"))

(defn deepseek-listing
  "TEXT, DeepSeek's closing answer => [answer listed]: the ANSWER: line (and
  prose under it before the first JSON line), and its JSON lines as [url summary date]."
  [text]
  (var answer nil)
  (def listed @[])
  (each raw (string/split "\n" text)
    (def line (string/trim raw " \t`-*\r"))
    (cond
      (empty? line) nil
      (= 123 (line 0))
      (let [o (try (json/decode line) ([_] nil))]
        (when-let [url (and (dictionary? o) (text-of (o "url")))]
          (array/push listed [url (or (str-of (o "summary")) "") (text-of (o "date"))])))
      (and (nil? answer) (= "answer:" (string/ascii-lower (string/slice line 0 (min 7 (length line))))))
      (set answer (string/trim (string/slice line 7) " "))
      (and answer (empty? listed))
      (set answer (string answer " " line))))
  [answer listed])

(defn- deepseek-search
  "DeepSeek's own web search for QUERY, KEY its API key => [answer hits]."
  [key query n]
  (def object (decode-json
                (http-text "POST" (endpoints "deepseek")
                           :headers [;(json-headers) ["x-api-key" key] ["anthropic-version" "2023-06-01"]]
                           :content @{"model" deepseek-model "max_tokens" 2048
                                      "thinking" @{"type" "disabled"}
                                      "tools" [@{"type" "web_search_20250305" "name" "web_search" "max_uses" 2}]
                                      "messages" [@{"role" "user" "content" (deepseek-prompt query)}]}
                           :timeout 90)))
  (def searched @[])
  (var closing @[])
  (var ran false)
  (def errors @[])
  (each block (let [c (and (dictionary? object) (object "content"))] (if (indexed? c) c []))
    (def type (and (dictionary? block) (block "type")))
    (cond
      (= type "web_search_tool_result")
      (do (set ran true) (set closing @[])
        (def rows (block "content"))
        (if (and (indexed? rows) (not (empty? rows)))
          (each row rows (when (and (dictionary? row) (= "web_search_result" (row "type"))) (array/push searched row)))
          (array/push errors (or (text-of (get-in block ["content" "error_code"])) "failed"))))
      (= type "text") (array/push closing (or (str-of (block "text")) ""))))
  (unless ran (fail "ran no web search"))
  (when (and (empty? searched) (not (empty? errors)))
    (fail "web search " (string/join errors ", ")))
  (def [answer listed] (deepseek-listing (string/join closing "\n")))
  (def by-url @{})
  (each row searched (when-let [u (text-of (row "url"))] (unless (by-url u) (put by-url u row))))
  (def seen @{})
  (def rows @[])
  (defn add [url snippet date]
    (when-let [row (by-url url)]
      (unless (seen url)
        (put seen url true)
        (array/push rows (make-row (text-of (row "title")) url snippet
                                   (if (iso-date date) date (text-of (row "page_age"))))))))
  (each [url summary date] listed (add url summary date))
  (each row searched (add (text-of (row "url")) "" nil))
  [(when (and answer (not (empty? answer))) (clip answer deepseek-answer-limit :ellipsis "…"))
   (first-hits n rows)])

# ------------------------------------------------------------- exa, keyless

(defn- line-value
  "The rest of the first line of TEXT that starts with PREFIX (then blanks), or nil."
  [text prefix &opt word]
  (var res nil)
  (each l (string/split "\n" text)
    (when (and (nil? res) (string/has-prefix? prefix l))
      (def v (string/triml (string/slice l (length prefix)) " \t"))
      (set res (if word (first (filter |(not (empty? $)) (string/split " " (string/replace-all "\t" " " v)))) (string/trimr v "\r")))))
  res)

(defn exa-block-results
  "Hits from the MCP tool's text: Title: / URL: / Published: / Highlights:
  blocks separated by --- lines."
  [text]
  (def blocks @[])
  (var cur @[])
  (each l (string/split "\n" text)
    (if (peg/match ~(* "---" (any (set " \t")) -1) l)
      (do (array/push blocks (string/join cur "\n")) (set cur @[]))
      (array/push cur l)))
  (array/push blocks (string/join cur "\n"))
  (seq [block :in blocks]
    (def hi (string/find "Highlights:" block))
    (def highlights
      (if hi
        (let [rest (string/triml (string/slice block (+ hi 11)) " \t")
              rest (if (string/has-prefix? "\n" rest) (string/slice rest 1) rest)]
          (string/join (map |(if (= "..." $) " " $) (string/split "\n" rest)) "\n"))
        ""))
    (make-row (line-value block "Title:") (line-value block "URL:" true) highlights
              (line-value block "Published:" true))))

(defn- exa-mcp [tool arguments timeout]
  (http-text "POST" (string (endpoints "exa-mcp") "?tools=" tool)
             :headers [["accept" "application/json, text/event-stream"] ["content-type" "application/json"]]
             :content @{"jsonrpc" "2.0" "id" 1 "method" "tools/call"
                        "params" @{"name" tool "arguments" arguments}}
             :timeout timeout))

(defn exa-mcp-text
  "The tool's text inside the MCP endpoint's SSE TEXT: the last event's data
  lines decoded, result.content[0].text. A JSON-RPC error fails."
  [text]
  (var data nil)
  (def feed (http/sse-parser (fn [e] (set data (e :data)))))
  (feed text) (feed "\n\n")
  (def object (decode-json (or data (string/trim text))))
  (def content (get-in object ["result" "content"]))
  (def first-text (when (and (indexed? content) (not (empty? content))) (str-of (get-in content [0 "text"]))))
  (def error-text (or (text-of (get-in object ["error" "message"]))
                      (and (= true (get-in object ["result" "isError"])) first-text)))
  (when error-text (fail error-text))
  (or first-text ""))

(defn- exa-mcp-results [text]
  (def inner (exa-mcp-text text))
  (def j (when (string/has-prefix? "{" (string/triml inner " ")) (try (json/decode inner) ([_] nil))))
  (if (dictionary? j)
    (seq [row :in (let [r (j "results")] (if (indexed? r) r []))]
      (def hl (row "highlights"))
      (make-row (text-of (row "title")) (text-of (row "url"))
                (if (and (indexed? hl) (not (empty? hl))) (string/join (map string hl) " ") (or (str-of (row "text")) ""))
                (text-of (row "publishedDate"))))
    (exa-block-results inner)))

(defn- exa-keyless-search [query n]
  [nil (first-hits n (exa-mcp-results (exa-mcp "web_search_exa" @{"query" query "objective" query "numResults" n} 30)))])

# ------------------------------------------------------------- arxiv

(def- field-names ["au" "ti" "abs" "co" "jr" "cat" "rn" "all" "id" "doi"])

(defn arxiv-query
  "QUERY as the API's search_query: arXiv's own field syntax verbatim, else
  every term as all:TERM joined with AND (a bare term list is the API's OR)."
  [query]
  (def text (string/trim query " \t\n"))
  (def low (string/ascii-lower text))
  (def fielded (some (fn [f] (var at (string/find (string f ":") low)) (var ok false)
                       (while (and at (not ok))
                         (if (word? (get low (dec at))) (set at (string/find (string f ":") low (inc at))) (set ok true)))
                       ok)
                     field-names))
  (if fielded text
    (let [terms (filter |(not (empty? $)) (peg/match ~(any (+ (<- (some (if-not :s 1))) :s)) text))]
      (string/join (map |(string "all:" $) (if (empty? terms) [""] terms)) " AND "))))

(defn- tag-text [block tag]
  (when-let [a (string/find (string "<" tag ">") block)
             b (string/find (string "</" tag ">") block a)]
    (string/slice block (+ a (length tag) 2) b)))

(defn arxiv-parse
  "The first N hits on the Atom FEED, in the API's order."
  [feed n]
  (def entries @[])
  (var at (string/find "<entry>" feed))
  (while at
    (def end (string/find "</entry>" feed at))
    (def block (string/slice feed (+ at 7) (or end (length feed))))
    (def id (one-line (decode-entities (or (tag-text block "id") ""))))
    (unless (empty? id)
      (array/push entries
                  (make-row (decode-entities (or (tag-text block "title") ""))
                            (if (string/has-prefix? "http://" id) (string "https://" (string/slice id 7)) id)
                            (decode-entities (or (tag-text block "summary") ""))
                            (one-line (tag-text block "published")))))
    (set at (when end (string/find "<entry>" feed end))))
  (first-hits n entries))

(defn- arxiv-search [query n]
  [nil (arxiv-parse (http-text "GET" (string (endpoints "arxiv") "?search_query=" (url-encode (arxiv-query query))
                                            "&start=0&max_results=" n)
                               :headers [["user-agent" user-agent]
                                         ["accept" "application/atom+xml,application/xml;q=0.9,*/*;q=0.8"]]
                               :timeout 30)
                    n)])

# ------------------------------------------------------------- duckduckgo

(defn- ddg-anchor
  "[href inner-text] of the first <a ...class=\"CLASS\"...> in BLOCK, or nil."
  [block low class]
  (var at (string/find "<a" low))
  (var res nil)
  (while (and at (nil? res))
    (if-let [_ (not (word? (get low (+ at 2))))
             gt (string/find ">" low at)
             _ (string/find (string "class=\"" class "\"") (string/slice low at gt))]
      (let [tag (string/slice block at gt)
            h (string/find "href=\"" tag)
            href (when h (let [e (string/find "\"" tag (+ h 6))] (when e (decode-entities (string/slice tag (+ h 6) e)))))
            close (string/find "</a" low (inc gt))
            inner (string/slice block (inc gt) (or close (length block)))]
        (set res [href (one-line (decode-entities (replace-tags inner " ")))]))
      (set at (string/find "<a" low (inc at)))))
  res)

(defn- ddg-target [href]
  (def u (or (when-let [i (or (string/find "?uddg=" href) (string/find "&uddg=" href))]
               (let [v (string/slice href (+ i 6))
                     e (string/find "&" v)]
                 (url-decode (if e (string/slice v 0 e) v))))
             href))
  (when (and (string? u) (or (string/has-prefix? "http://" u) (string/has-prefix? "https://" u))) u))

(defn duckduckgo-parse
  "The first N organic hits on the HTML endpoint's page, ad blocks skipped."
  [html n]
  (def low (string/ascii-lower html))
  (def starts @[])
  (var at (string/find "<div" low))
  (while at
    (var k (+ at 4))
    (def ws k)
    (while (space? (get low k)) (++ k))
    (when (and (> k ws) (string/has-prefix? "class=\"result" (string/slice low k (min (length low) (+ k 13)))))
      (var m (+ k 13))
      (def ws2 m)
      (while (space? (get low m)) (++ m))
      (when (and (> m ws2) (string/has-prefix? "results_links" (string/slice low m (min (length low) (+ m 13))))
                 (string/find "\"" low m))
        (array/push starts at)))
    (set at (string/find "<div" low (inc at))))
  (def results @[])
  (eachp [i start] starts
    (when (< (length results) n)
      (def stop (get starts (inc i) (length html)))
      (def block (string/slice html start stop))
      (def blow (string/slice low start stop))
      (def opener (string/slice blow 0 (or (string/find ">" blow) (length blow))))
      (unless (string/find "result--ad" opener)
        (when-let [[href title] (ddg-anchor block blow "result__a")
                   url (and href (ddg-target href))]
          (def hit (make-row title url (or (get (ddg-anchor block blow "result__snippet") 1) "") nil))
          (when (and hit (not (find |(= ($ :url) (hit :url)) results)))
            (array/push results hit))))))
  results)

(defn- duckduckgo-search [query n]
  (def [body status] (http-call "POST" (endpoints "duckduckgo")
                                :headers (browser-headers "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8"
                                                          [["content-type" "application/x-www-form-urlencoded"]
                                                           ["referer" "https://html.duckduckgo.com/"]])
                                :content (string "q=" (url-encode query) "&kl=us-en")
                                :timeout 20))
  (unless (= status 200) (fail "HTTP " status (if (= status 202) ", its bot challenge" "")))
  [nil (duckduckgo-parse body n)])

# ------------------------------------------------------------- the merge

(defn canonical-url
  "URL as the key two engines' spellings of one page share: host lowercased,
  the fragment gone, a trailing slash gone, utm_* parameters gone."
  [url]
  (def i (string/find "://" url))
  (if (nil? i) url
    (let [rest (string/slice url (+ i 3))
          rest (if-let [h (string/find "#" rest)] (string/slice rest 0 h) rest)
          q (string/find "?" rest)
          before (if q (string/slice rest 0 q) rest)
          query (when q (string/slice rest (inc q)))
          slash (string/find "/" before)
          authority (if slash (string/slice before 0 slash) before)
          path (if slash (string/slice before slash) "")
          host (let [a (if-let [at (string/find "@" authority)] (string/slice authority (inc at)) authority)
                     c (string/find ":" a)]
                 (string/ascii-lower (if c (string/slice a 0 c) a)))
          kept (when query (filter |(and (not (empty? $)) (not (string/has-prefix? "utm_" (url-decode $))))
                                   (string/split "&" query)))]
      (string host (string/trimr path "/") (if (and kept (not (empty? kept))) (string "?" (string/join kept "&")) "")))))

(defn merge-hits
  "The first N of the engines' hit lists merged: one entry per canonical url,
  ranked by how many engines named it, then the best rank any gave it, then
  first-seen order. The longest snippet and any date survive."
  [per-engine n]
  (def table @{})
  (def tallies @[])
  (each hits per-engine
    (eachp [rank hit] hits
      (def k (canonical-url (hit :url)))
      (def tally (or (table k)
                     (let [t @{:hit (table/clone hit) :engines 0 :best rank :order (length tallies)}]
                       (put table k t) (array/push tallies t) t)))
      (def kept (tally :hit))
      (++ (tally :engines))
      (put tally :best (min (tally :best) rank))
      (when (> (length (hit :snippet)) (length (kept :snippet))) (put kept :snippet (hit :snippet)))
      (unless (kept :date) (put kept :date (hit :date)))))
  (def sorted (sort-by |[(- ($ :engines)) ($ :best) ($ :order)] tallies))
  (map |($ :hit) (first-hits n sorted)))

# ------------------------------------------------------------- the render

(defn render-search
  "The answer text: each note in brackets, the provider's answer when it gave
  one, then one numbered line per hit with its url under it."
  [query answer hits notes]
  (def out @"")
  (each note notes (buffer/push out "[" note "]\n"))
  (unless (empty? notes) (buffer/push out "\n"))
  (when (and (string? answer) (not (empty? (string/trim answer " \n"))))
    (buffer/push out (string/trim answer " \n") "\n\n"))
  (if (empty? hits)
    (buffer/push out "No results for " (quoted query) ".")
    (eachp [i hit] hits
      (when (pos? i) (buffer/push out "\n\n"))
      (buffer/push out (string (inc i)) ". " (hit :title)
                   (if (empty? (hit :snippet)) "" (string " — " (hit :snippet)))
                   (if (hit :date) (string " (" (hit :date) ")") "")
                   "\n   " (hit :url))))
  (clip (string out) search-limit :disclose true))

# ------------------------------------------------------------- search

(defn- ask
  "ENGINE's answer for QUERY => [answer hits nil], or [nil nil note] when it failed."
  [engine query n key]
  (try
    (let [[a h] (cond (= engine "arxiv") (arxiv-search query n)
                      (= engine "duckduckgo") (duckduckgo-search query n)
                      (and (= engine "exa") (nil? key)) (exa-keyless-search query n)
                      (= engine "deepseek") (deepseek-search key query n)
                      (api-search engine key query n))]
      [a h nil])
    ([e fib]
      (if (= e registry/cancel-signal) (propagate e fib)
        [nil nil (redact (one-line (error-text e) :cap 200))]))))

(defn search
  "Web search for QUERY. :n results (default websearch.max_results, 5; at most
  10). :provider asks one of brave, exa, tavily, deepseek, duckduckgo,
  firecrawl, arxiv first. Returns text: [notes], a provider's answer, then one
  numbered line per result and its url."
  [query &named provider n]
  (guarded
    (fn []
      (def s (running-settings))
      (def keys (s :keys))
      (def first-engine
        (cond
          (nil? provider) (s :provider)
          (not (string? provider)) (fail "provider must be a string naming one of " (string/join provider-names ", "))
          (not (index-of provider provider-names))
          (fail "unknown provider " (quoted provider) ": one of " (string/join provider-names ", "))
          provider))
      (def n (min (max (if (int? n) n (s :max-results)) 1) 10))
      (unless (and (bytes? query) (not (empty? (string/trim query " "))))
        (fail "query must be a non-empty string"))
      (def query (string query))
      (def notes @[])
      (defn note [& parts] (array/push notes (string ;parts)))
      (prompt :answered
        # Tier 0: a keyless engine with no floor place (arxiv) answers alone when named.
        (when (index-of first-engine named-keyless)
          (def [a h f] (ask first-engine query n nil))
          (if f (note first-engine ": " f) (return :answered (render-search query a h notes))))
        # Tier 1: the keyed providers, the first one first.
        (def keyed (if (and (index-of first-engine floor-engines)
                            (not (and (= first-engine "exa") (find |(= "exa" ($ 0)) keys))))
                     []
                     (distinct [first-engine ;(map first keys)])))
        (each engine keyed
          (def key (get (find |(= engine ($ 0)) keys) 1))
          (cond
            (not (index-of engine keyed-providers)) nil
            (nil? key) (note engine " has no api_key (websearch.providers." engine ".api_key); answered without it")
            (let [[a h f] (ask engine query n key)]
              (cond f (note engine ": " f)
                    (or (not (empty? h)) (and (string? a) (not (empty? a))))
                    (return :answered (render-search query a h notes))
                    (note engine ": no results")))))
        # Tier 2: the public floor, every engine asked and the hits merged.
        (def per-engine @[])
        (each engine (if (index-of first-engine floor-engines)
                       [first-engine ;(filter |(not= $ first-engine) floor-engines)]
                       floor-engines)
          (def [_ h f] (ask engine query floor-window (get (find |(= engine ($ 0)) keys) 1)))
          (if f (note engine ": " f) (array/push per-engine h)))
        (when (empty? per-engine)
          (fail "no engine answered " (quoted query) ": " (string/join notes "; ")))
        (render-search query nil (merge-hits per-engine n) notes)))))

# ------------------------------------------------------------- fetch: readers

(var pdf-converter
  "The argv that prints the text of the PDF at PATH, or nil when this box has
  neither pdftotext (poppler) nor python3 with pypdf."
  (fn [path]
    (cond
      (zero? ((util/run ["sh" "-c" "command -v pdftotext >/dev/null 2>&1"]) :code)) ["pdftotext" "-layout" path "-"]
      (zero? (try ((util/run ["python3" "-c" "import pypdf"]) :code) ([_] 1)))
      ["python3" "-c" "import sys, pypdf\nprint('\\n'.join((page.extract_text() or '') for page in pypdf.PdfReader(sys.argv[1]).pages))" path])))

(defn- convert-pdf
  "OCTETS, a PDF, as [text nil] through the converter this box has, or [nil why]."
  [octets]
  (def path (util/path-join (or (os/getenv "TMPDIR") "/tmp") (string "websearch-" (util/token 6) ".pdf")))
  (spit path octets)
  (defer (try (os/rm path) ([_] nil))
    (def argv (pdf-converter path))
    (if (nil? argv)
      [nil "no PDF converter on this box (poppler's pdftotext, or python's pypdf)"]
      (let [r (try (ev/with-deadline 60 (util/run argv)) ([_] nil))
            text (when r (r :out))]
        (if (and (string? text) (not (empty? (string/trim text))))
          [(strip-controls text) nil]
          [nil (string (first argv) " produced no text")])))))

(defn- unreadable [why &named title text] (error @{:unreadable why :title title :text text}))

(defn- pdf-type? [ct] (and (string? ct) (string/find "application/pdf" (string/ascii-lower ct))))

(defn- latin-1? [ct]
  (and (string? ct) (some |(string/find $ (string/ascii-lower ct)) ["iso-8859-1" "latin1" "latin-1" "windows-1252"])))

(defn- decode-octets
  "OCTETS as UTF-8 text, a Latin-1 or Windows-1252 page converted."
  [octets ct]
  (if (latin-1? ct)
    (let [out @""] (each b octets (if (< b 0x80) (buffer/push-byte out b) (buffer/push out (utf8 b)))) (string out))
    (string octets)))

(defn- read-http [url s]
  (defn cap-for [headers] (if (pdf-type? (get headers "content-type")) (max pdf-max-bytes (s :max-bytes)) (s :max-bytes)))
  (def [octets status headers truncated]
    (http-call "GET" url :headers (browser-headers "text/html,application/xhtml+xml,application/xml;q=0.9,application/pdf;q=0.8,text/plain;q=0.8,*/*;q=0.5")
               :timeout 30 :max-bytes cap-for))
  (unless (= status 200)
    (if (index-of status [401 403 406 429])
      (unreadable (string "HTTP " status))
      (fail "HTTP " status " fetching " url)))
  (def cut (when truncated (string "[cut at " (commas (cap-for headers)) " bytes (fetch.max_bytes): the page is longer]")))
  (def ct (get headers "content-type"))
  (def type (string/ascii-lower (or ct "")))
  (def head (string/ascii-lower (string/slice octets 0 (min 1024 (length octets)))))
  (defn done [title text] [title (if cut (string text "\n\n" cut) text)])
  (cond
    (if (nil? ct) (or (string/find "<html" head) (string/find "<!doctype" head))
      (or (string/find "text/html" type) (string/find "application/xhtml" type)))
    (let [[text title shell] (extract-text (decode-octets octets ct))]
      (if shell
        (unreadable "JavaScript-rendered, little text reached here" :title (or title "(untitled)") :text text)
        (done (or title "(untitled)") text)))
    (or (pdf-type? ct) (and (string/has-prefix? "%pdf-" head) (or (nil? ct) (string/find "octet-stream" type))))
    (let [[text why] (convert-pdf octets)]
      (if text (done "(pdf)" text)
        (unreadable (string "a PDF, " why (if truncated (string ", and only its first " (commas (cap-for headers)) " bytes came") "")))))
    (or (nil? ct) (string/has-prefix? "text/" type)
        (some |(string/find $ type) ["application/json" "application/xml" "application/javascript" "+json" "+xml"]))
    (done "(text)" (string/trim (decode-octets octets ct) "\n\r "))
    (unreadable (string ct ", not text"))))

(defn- read-firecrawl [url s]
  (def object (decode-json (http-text "POST" (endpoints "firecrawl-scrape") :headers (json-headers (key-of "firecrawl"))
                                      :content @{"url" url "formats" ["markdown"]} :timeout 40)))
  (def page-status (get-in object ["data" "metadata" "statusCode"]))
  (def markdown (get-in object ["data" "markdown"]))
  (when (= false (object "success"))
    (fail (or (text-of (object "error")) "firecrawl request failed")))
  (when (and (number? page-status) (>= page-status 400)) (fail "HTTP " page-status " at the page"))
  (unless (and (string? markdown) (not (empty? (string/trim markdown " \n")))) (fail "no text came back"))
  [(or (text-of (get-in object ["data" "metadata" "title"])) "(untitled)") (strip-controls markdown)])

(defn- read-exa [url s]
  (def text (exa-mcp-text (exa-mcp "web_fetch_exa" @{"urls" [url] "maxCharacters" hosted-characters} 40)))
  (when (empty? (string/trim text " \n")) (fail "no text came back"))
  (def lines (string/split "\n" text))
  (def title (when (string/has-prefix? "# " (first lines)) (one-line (string/slice (first lines) 2))))
  (def blank (index-of "" lines))
  (def body (if (and title blank) (array/slice lines (inc blank)) lines))
  [(or title "(untitled)") (strip-controls (string/join body "\n"))])

(defn- read-jina [url s]
  (def [octets status _ truncated]
    (http-call "GET" (string (endpoints "jina") url) :headers [["accept" "text/markdown"] ["user-agent" user-agent]]
               :timeout 30 :max-bytes (s :max-bytes)))
  (unless (= status 200) (fail "HTTP " status " from the jina reader"))
  (def body (string octets))
  (def marker (string/find jina-marker body))
  (def title (one-line (or (line-value body "Title:") "")))
  (def text (strip-controls (string/slice body (if marker (+ marker (length jina-marker)) 0))))
  [(if (empty? title) "(untitled)" title)
   (if truncated (string text "\n\n[cut at " (commas (s :max-bytes)) " bytes (fetch.max_bytes): the page is longer]") text)])

(defn- browser-hint []
  (when (= :loaded (get-in cells/state [:cells "chrome" :status]))
    "the chrome cell reads it as a browser: (chrome/navigate url) then (chrome/snapshot)"))

(defn- read-page
  "URL as a page read by READER -- or, from http on, by the first of the
  chain that can, every reader that could not a note on the page."
  [url reader s]
  (def notes @[])
  (var fallback nil)
  (var page nil)
  (each name (if (= reader "http") chain [reader])
    (unless page
      (def [title text why]
        (try
          (let [[ti te] (case name
                          "http" (read-http url s)
                          "firecrawl" (read-firecrawl url s)
                          "exa" (read-exa url s)
                          (read-jina url s))]
            [ti te nil])
          ([e fib]
            (cond
              (= e registry/cancel-signal) (propagate e fib)
              (and (dictionary? e) (e :unreadable))
              (do (when (e :text) (set fallback [(e :title) (e :text)])) [nil nil (e :unreadable)])
              [nil nil (redact (one-line (error-text e) :cap 200))]))))
      (if why
        (do (when (and (= name "http") (string/find "HTTP 404" why)) (fail why))
          (array/push notes (string name ": " why)))
        (set page @{:url url :reader reader :title title :text text :fetched-at (os/time)
                    :notes (if (empty? notes) @[]
                             (array/push (array/slice notes 0 -2) (string (last notes) "; read by " name)))}))))
  (cond
    page page
    fallback @{:url url :reader reader :title (fallback 0) :text (fallback 1) :fetched-at (os/time)
               :notes (array/push notes (string "the local reader's text is what there is"
                                                (if-let [h (browser-hint)] (string "; " h) "")))}
    (fail "no reader could read " url ": " (string/join notes "; ") (if-let [h (browser-hint)] (string "; " h) ""))))

(def pages "Fetched pages, newest first." @[])

(defn- cached-page [url reader s]
  (unless (bytes? url) (fail "url must be a string"))
  (unless (index-of reader readers)
    (fail "unknown reader " (if (bytes? reader) (quoted reader) (string/format "%j" reader)) ": one of " (string/join readers ", ")))
  (unless (or (string/has-prefix? "http://" url) (string/has-prefix? "https://" url))
    (fail "only http(s) URLs are fetched, got " (quoted url)))
  (defn same? [p] (and (= (p :url) url) (= (p :reader) reader)))
  (def hit (find same? pages))
  (when (and hit (> (- (os/time) (hit :fetched-at)) 3600))
    (array/remove pages (index-of hit pages)))
  (if (and hit (index-of hit pages)) hit
    (let [page (read-page url reader s)]
      (when-let [old (find same? pages)] (array/remove pages (index-of old pages)))
      (array/insert pages 0 page)
      (when (> (length pages) page-capacity) (array/remove pages page-capacity (- (length pages) page-capacity)))
      page)))

(defn fetch
  "URL as readable text: title, url, then up to :limit characters (default
  fetch.limit, 6000; at most 7000) from :offset. A cut result ends with the
  exact call that reads the next slice; the page is cached for an hour.
  :reader \"firecrawl\"|\"exa\"|\"jina\" reads with that one alone."
  [url &named offset limit reader]
  (guarded
    (fn []
      (def s (running-settings))
      (def offset (if (nil? offset) 0 offset))
      (def reader (or reader (s :reader)))
      (def limit (min (max (if (int? limit) limit (s :limit)) limit-floor) 7000))
      (unless (and (int? offset) (>= offset 0)) (fail "offset must be a non-negative integer"))
      (def page (cached-page url reader s))
      (def text (page :text))
      (def total (ulen text))
      (def end (min (+ offset limit) total))
      (when (and (pos? total) (>= offset total))
        (fail "offset " offset " is past the end: the page has " total " chars"))
      (string (page :title) "\n" (page :url)
              (string/join (map |(string "\n[" $ "]") (page :notes)))
              "\n\n" (if (pos? total) (uslice text offset end) "(no text)")
              (if (< end total)
                (string "\n\nShowing " offset "-" end " of " (commas total) " chars; (web/fetch "
                        (quoted (page :url)) " :offset " end ") for the next slice")
                "")))))

# ------------------------------------------------------------- the manual

(def primer
  ``Web access is available through the websearch cell: two Janet functions called through eval. Both return a string.
  (web/search "query" :n 5 :provider "brave")   n results (default 5, max 10). Each result is one numbered
      line - title, snippet, date when known - with its url under it. A configured provider
      (:provider "brave"|"exa"|"tavily"|"deepseek", or websearch.provider) answers alone and may put its own
      answer on top; with no key the public floor answers: DuckDuckGo, Firecrawl and Exa merged, the
      pages most of them name first. An engine that fails, or a keyed provider named without a
      key, is a [note] above the results, never an error. (:provider "arxiv") is keyless and
      searches papers instead of the web - title, abstract, date, the abs url - never merged into
      the floor; web/fetch reads a paper's abs page or PDF once you know its id.
  (web/fetch "https://..." :offset 0 :limit 6000 :reader "http")   a page as readable text: title, url, then up
      to :limit chars (default 6000, max 7000) from :offset (default 0). A cut result ends with
      "Showing A-B of N chars; (web/fetch url :offset B) for the next slice" - call exactly that to
      read on; the page is cached, so it costs no second download. The page is read here first:
      HTML becomes text with links as "text (url)", a PDF is converted, other text comes verbatim, a
      page over 5 MB is read to the cap and says so. What cannot be read here - a JavaScript page, a
      host that refused, a document - goes to Firecrawl, then Exa, each failure a [note] under the
      url naming who answered; :reader "firecrawl"|"exa" reads with that one alone.
Doctrine: search to discover, fetch a url you already know. Read the numbered list before a second
search: when a line already answers, stop - do not fetch it to confirm. A second search is for a new
question, not the same one reworded. Cite urls in your answer. Pass yield_time_ms 60000 on an eval
that fetches: a page that goes to a second reader can take a minute. WEBSEARCH-ERROR names
the problem; retry a failing call at most once, with a different url or query.``)

(define-cell websearch
  :section ["websearch"]
  :export ["web/search" search "Web search: (web/search \"query\" :n 5 :provider \"brave\"); see (help :web)."]
  :export ["web/fetch" fetch "A page as bounded text: (web/fetch url :offset 0 :limit 6000 :reader \"http\")."]
  :export ["web/provider-key" provider-key "The search key websearch.providers.NAME.api_key, while the cell runs."]
  :help [:web "web/search finds pages or papers (arxiv), web/fetch reads a page or a PDF" primer]
  :start (fn [cfg]
           (when (= false (get cfg "enabled")) (break nil))
           (set settings (read-settings cfg))
           (fn [] (set settings nil) (array/clear pages))))
