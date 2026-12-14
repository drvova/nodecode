# image.janet -- Grok Imagine: one picture from a prompt, on the xAI sign-in.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-xai-oauth in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT), itself from oh-my-pi's openai-images
# xAI branch (see NOTICE).
#
# The xai_oauth_image tool: a prompt, a leaf filename inside media_root,
# never an overwrite. It asks POST {base_url}/images/generations with the
# access token /xai-oauth login kept, refreshed first when it is about to
# expire. Nothing else asks in its place: not XAI_OAUTH_TOKEN, not a key
# /connect saved, not a configured API key. xAI's bytes are written as they
# came (no re-encode), under the extension of the format they are, so
# fox.png asked and a JPEG answered lands as fox.jpg.
#
# Quota: the answer carries the usage object and the x-ratelimit-* headers
# exactly as xAI sent them, and says so when xAI sent none. It never
# computes a remaining-images figure; xAI reports none.

(def image-tool "The tool's name." "xai_oauth_image")
(def image-seconds "Seconds one image request may take." 180)
(def aspect-ratios ["1:1" "3:4" "4:3" "9:16" "16:9" "2:3" "3:2" "9:19.5" "19.5:9" "9:20" "20:9"
                    "1:2" "2:1" "21:9" "5:2" "auto"])
(def resolutions ["1k" "1.5k" "2k"])
(def image-arguments "Every argument the tool takes; any other is refused." ["prompt" "output" "aspect_ratio" "resolution"])
(def image-types "The extensions an output name may carry." ["png" "jpg" "jpeg" "webp"])

(def image-description
  "Generate one image from a prompt with Grok Imagine through the xAI sign-in (/xai-oauth login), never an API key. output is a leaf filename in media_root ending .png, .jpg, .jpeg or .webp; xAI's own bytes are kept, so the extension follows the format xAI returns (usually JPEG: fox.png becomes fox.jpg). Never overwrites. The answer gives path, mime_type, and the usage and rate-limit headers xAI reported; xAI reports no image quota.")

(def image-schema
  {"type" "object"
   "required" ["prompt" "output"]
   "additionalProperties" false
   "properties" {"prompt" {"type" "string" "description" "what to picture"}
                 "output" {"type" "string" "description" "a new leaf filename inside media_root"}
                 "aspect_ratio" {"type" "string" "enum" aspect-ratios "default" "1:1"}
                 "resolution" {"type" "string" "enum" resolutions "default" "1k"}}})

(defn- refuse [& parts] (error (string ;parts)))

(defn image-argument
  "The string argument NAME of ARGS, else DEFAULT; refused when it is not a
  string or, with CHOICES, not one of them."
  [args name &opt choices default]
  (def v (get args name))
  (cond (nil? v) default
        (not (string? v)) (refuse name " must be a string")
        (and choices (not (index-of v choices)))
        (refuse name " must be one of " (string/join choices ", ") "; not " (string/format "%j" v))
        v))

(defn output-parts
  "[STEM TYPE] of the output NAME, TYPE lowercased; refused unless NAME is a
  leaf filename ending in one of image-types."
  [name]
  (def dot (when (string? name) (last (string/find-all "." name))))
  (def type (when (and dot (pos? dot)) (string/ascii-lower (string/slice name (inc dot)))))
  (unless (and type (index-of type image-types)
               (not (some |(or (index-of $ (string/bytes "/\\:")) (< $ 32) (= $ 127)) name)))
    (refuse "output must be a leaf filename inside media_root ending .png, .jpg, .jpeg or .webp, not "
            (string/format "%j" name)))
  (def stem (string/slice name 0 dot))
  (def longest (inc (max ;(map length image-types))))
  # whichever format xAI answers, the stem under every type must be a name a
  # filesystem holds, or the taken check would miss it and xAI be asked
  (when (> (+ (length stem) longest) 255)
    (refuse "output " (string/format "%j" name) " is too long: the name before its extension may take at most "
            (- 255 longest) " bytes"))
  [stem type])

(defn media-root
  "The media_root directory, ending in a separator; it must exist."
  []
  (def root (settings :media-root))
  (def full (try (os/realpath root) ([_] nil)))
  (unless (and full (= :directory (os/stat full :mode)))
    (refuse "media_root " (string/format "%j" root) " is not an existing directory"))
  (if (or (string/has-suffix? "/" full) (string/has-suffix? "\\" full)) full (string full "/")))

(defn- taken? [path] (truthy? (os/lstat path)))

(defn refuse-taken
  "Refuse when NAME, or STEM under any of image-types, is already in ROOT."
  [root name stem]
  (each leaf [name ;(map |(string stem "." $) image-types)]
    (when (taken? (string root leaf))
      (refuse leaf " already exists in media_root; choose a new filename"))))

(defn image-token
  "The kept sign-in's access token, refreshed first when it is about to
  expire; refused when there is none. Never a key or a token variable."
  []
  (def e (fresh-entry))
  (def token (when e (e "access_token")))
  (unless (and (string? token) (not (util/blank? token)))
    (refuse "xai_oauth_image needs the xAI sign-in: run /xai-oauth login. It never uses an API key, a saved key or XAI_OAUTH_TOKEN."))
  token)

(defn images-url
  "Where images/generations is served: base_url's, which must be https on
  x.ai, the only place the sign-in's token is sent."
  []
  (def base (string/trimr (settings :base) "/"))
  (unless ((endpoints :trusted?) base)
    (refuse "base_url " (string/format "%j" base) " is not an https x.ai address; the sign-in token is only sent to xAI"))
  (string base "/images/generations"))

(defn refusal-words
  "What xAI said in a refused answer R: its error or message, else an excerpt."
  [r]
  (def j (r :json))
  (def t (or (r :text) ""))
  (or (when (dictionary? j)
        (def e (j "error"))
        (or (when (string? e) e) (when (dictionary? e) (when (string? (e "message")) (e "message")))
            (when (string? (j "message")) (j "message"))))
      (string/slice t 0 (min 500 (length t)))))

(defn- bytes-at? [bytes offset sig]
  (and (>= (length bytes) (+ offset (length sig)))
       (all identity (seq [i :range [0 (length sig)]] (= (bytes (+ offset i)) (sig i))))))

(defn image-format
  "[MIME TYPE] of BYTES by their magic numbers; refused unless PNG, JPEG or WebP."
  [bytes]
  (cond (bytes-at? bytes 0 [137 80 78 71 13 10 26 10]) ["image/png" "png"]
        (bytes-at? bytes 0 [255 216 255]) ["image/jpeg" "jpg"]
        (and (bytes-at? bytes 0 [82 73 70 70]) (bytes-at? bytes 8 [87 69 66 80])) ["image/webp" "webp"]
        (refuse "xAI's bytes are not a PNG, JPEG or WebP; nothing was written")))

(defn final-name
  "NAME when its extension ASKED already names format TYPE, else STEM.TYPE."
  [name stem asked type]
  (if (or (= asked type) (and (= type "jpg") (= asked "jpeg"))) name (string stem "." type)))

(defn write-new-file
  "Write BYTES to PATH, which must not exist: created exclusively, and
  taken out again when the write fails."
  [path bytes leaf]
  (def f (try (os/open path :wce)
           ([e] (if (os/lstat path)
                  (refuse leaf " already exists in media_root; choose a new filename")
                  (refuse "could not write " leaf " in media_root: " e)))))
  (def ok (try (do (:write f bytes) (:close f) true)
            ([e] (try (:close f) ([_] nil)) (try (os/rm path) ([_] nil))
              (refuse "could not write " leaf " in media_root: " e))))
  ok)

(defn rate-limit
  "The x-ratelimit-* HEADERS xAI sent, as an object, or nil when none."
  [headers]
  (def out @{})
  (eachp [k v] (or headers {})
    (def n (string/ascii-lower (string k)))
    (when (string/has-prefix? "x-ratelimit" n) (put out n (string v))))
  (unless (empty? out) out))

(defn- pairs-text [o]
  (string/join (sort (seq [[k v] :pairs o] (string k "=" (if (dictionary? v) (json/encode v) v)))) ", "))

(defn limits-sentence
  "What xAI reported about cost and quota, with silence said as silence."
  [usage limits]
  (string (if (and (dictionary? usage) (not (empty? usage))) (string "xAI reported usage " (pairs-text usage)) "xAI reported no usage")
          "; "
          (if limits (string "rate-limit headers " (pairs-text limits)) "no rate-limit headers")
          "; xAI reports no image quota or remaining-images figure for the sign-in."))

(defn generate-image
  "The xai_oauth_image tool: ARGS checked, the taken names refused, then one
  images/generations request on the sign-in, its bytes written as a new
  file. => the answer as JSON text."
  [args ctx]
  (unless (dictionary? args) (refuse "the arguments must be a JSON object"))
  (eachp [k _] args
    (unless (index-of k image-arguments)
      (refuse "unknown argument " k "; " image-tool " takes " (string/join image-arguments ", "))))
  (def prompt (image-argument args "prompt"))
  (def name (image-argument args "output"))
  (def ratio (image-argument args "aspect_ratio" aspect-ratios "1:1"))
  (def resolution (image-argument args "resolution" resolutions "1k"))
  (def model (let [m (settings :image-model)] (if (util/blank? m) "grok-imagine-image" m)))
  (unless (and prompt (not (empty? (string/trim prompt " \t\n"))))
    (refuse "prompt must be a nonempty string"))
  (def [stem asked] (output-parts name))
  (def root (media-root))
  (refuse-taken root name stem)
  (def url (images-url))
  (def token (image-token))
  (def r (try (http/request {:method "POST" :url url :timeout image-seconds
                             :headers {"authorization" (string "Bearer " token) "content-type" "application/json"
                                       "accept" "application/json"}
                             :body (json/encode {"model" model "prompt" prompt "n" 1 "response_format" "b64_json"
                                                 "aspect_ratio" ratio "resolution" resolution})})
           ([e] (refuse url (if (or (= e "deadline expired") (= e :cancel))
                              (string " did not answer within " image-seconds " s")
                              (string " could not be reached: " e))))))
  (def answer {:status (r :status) :text (r :body) :json (try (json/decode (r :body)) ([_] nil))})
  (unless (and (number? (r :status)) (< (r :status) 400))
    (refuse "xAI refused the image request: HTTP " (r :status) ": " (refusal-words answer)))
  (def body (answer :json))
  (def datum (let [d (when (dictionary? body) (body "data"))]
               (when (and (indexed? d) (not (empty? d)) (dictionary? (d 0))) (d 0))))
  (def encoded (get datum "b64_json"))
  (def bytes (when (and (string? encoded) (not (empty? encoded))) (try (util/base64-decode encoded) ([_] nil))))
  (unless (and bytes (pos? (length bytes)))
    (refuse "xAI's answer carried no image bytes (b64_json); nothing was written: "
            (let [t (or (r :body) "")] (string/slice t 0 (min 500 (length t))))))
  (def [mime type] (image-format bytes))
  (def leaf (final-name name stem asked type))
  (def path (string root leaf))
  (def usage (when (dictionary? body) (let [u (body "usage")] (when (dictionary? u) u))))
  (def limits (rate-limit (r :headers)))
  (write-new-file path bytes leaf)
  (def out @{"path" path "mime_type" mime "requested" name "bytes" (length bytes) "model" model
             "limits" (limits-sentence usage limits) "access" "xai-oauth sign-in"})
  (when-let [m (get datum "mime_type")] (when (string? m) (put out "provider_mime_type" m)))
  (when-let [p (get datum "revised_prompt")] (when (string? p) (put out "revised_prompt" p)))
  (when usage (put out "usage" usage))
  (when limits (put out "rate_limit" limits))
  (json/encode out))
