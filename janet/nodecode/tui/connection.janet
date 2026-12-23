# connection.janet -- the footer's model name, green or red: who can read a
# prompt sent to the chosen model, and how it travels there.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/connection.lisp.  Two halves: what the wire says is
# measured (one exchange with the endpoint the chosen model's turns dial,
# nothing of the person's sent), and what the provider promises is read
# from `provider-terms`, matched on that endpoint's host.  Only NODECODE's
# own endpoint reached directly reads Private.
#
# The handshake's facts come from the TLS session itself (http/peer-facts,
# native/ncsys.c's tls/peer-facts): its protocol version, key-exchange
# group and the peer certificate's subject, issuer, validity and SHA-256
# fingerprint.  Upstream reads them off the same handshake it then sends
# its HEAD on; here the one HEAD exchange is both, and Cloudflare is read
# off its response headers.  A session that gives no facts (a plain
# transport) leaves :https alone, as upstream's WinHTTP fallback does.  The
# /privacy box that lists the rows is a slash command, the second agent's;
# `connection-dialog-rows` gives it its rows.

(import ../http)
(import ../util)
(import ../paths)
(import ../json)
(import ../provider)

(def provider-terms-checked "2026-10")

(def provider-terms
  "Each provider's terms (see the module head); a host on no row is unknown."
  [
   {:name "NODECODE" :own true :hosts ["api.nodecode.ai"] :ids ["nodecode" "nodecode-free"] :where "DE → NL" :eu true :stored "no" :trains :no :zdr :yes :source "nodecode.ai/privacy"}
   {:name "Anthropic" :hosts ["api.anthropic.com"] :ids ["anthropic"] :where "US" :stored "30 days" :trains :no :zdr :enterprise :source "privacy.anthropic.com"}
   {:name "OpenAI" :hosts ["api.openai.com"] :ids ["openai"] :where "US" :eu :option :stored "30 days" :trains :no :zdr :request :source "openai.com/policies"}
   {:name "Google" :hosts ["generativelanguage.googleapis.com"] :ids ["google"] :where "US" :stored "55 days" :trains :free-tier :zdr :no :source "ai.google.dev/gemini-api/terms"}
   {:name "Google Vertex" :hosts ["aiplatform.googleapis.com" "*-aiplatform.googleapis.com"] :ids ["google-vertex" "google-vertex-anthropic"] :where "US" :eu :option :stored "24 h cache" :trains :no :zdr :yes :source "cloud.google.com/vertex-ai"}
   {:name "Azure OpenAI" :hosts ["openai.azure.com" "services.ai.azure.com" "cognitiveservices.azure.com"] :ids ["azure" "azure-cognitive-services"] :where "US" :eu :option :stored "30 days" :trains :no :zdr :request :source "learn.microsoft.com/azure/ai-foundry"}
   {:name "AWS Bedrock" :hosts ["bedrock-runtime.*.amazonaws.com"] :ids ["amazon-bedrock"] :where "US" :eu :option :stored "no" :trains :no :zdr :yes :source "aws.amazon.com/bedrock/security-compliance"}
   {:name "xAI" :hosts ["api.x.ai"] :ids ["xai"] :where "US" :stored "30 days" :trains :no :zdr :enterprise :source "x.ai/legal"}
   {:name "Cohere" :hosts ["api.cohere.com" "api.cohere.ai"] :ids ["cohere"] :where "CA" :stored "30 days" :trains :no :zdr :request :source "cohere.com/privacy"}
   {:name "Perplexity" :hosts ["api.perplexity.ai"] :ids ["perplexity" "perplexity-agent"] :where "US" :stored "unknown" :trains :no :zdr :request :source "perplexity.ai/hub/legal"}
   {:name "Mistral" :hosts ["api.mistral.ai"] :ids ["mistral"] :where "FR" :eu true :stored "30 days" :trains :free-tier :zdr :request :source "legal.mistral.ai"}
   {:name "DeepSeek" :hosts ["api.deepseek.com"] :ids ["deepseek"] :where "CN" :stored "no limit" :trains :unknown :zdr :no :source "cdn.deepseek.com/policies"}
   {:name "OpenRouter" :router true :hosts ["openrouter.ai"] :ids ["openrouter"] :where "US" :eu :option :stored "no" :trains :no :zdr :yes :source "openrouter.ai/privacy"}
   {:name "Canopy Wave" :hosts ["canopywave.io"] :ids ["canopywave"] :where "US" :stored "no" :trains :no :zdr :yes :source "canopywave.com/zero-data-retention-policy"}
   {:name "Nebius" :hosts ["api.tokenfactory.nebius.com" "api.studio.nebius.com" "api.studio.nebius.ai"] :ids ["nebius"] :where "NL" :eu :option :stored "yes" :trains :drafts :zdr :yes :source "docs.tokenfactory.nebius.com/legal"}
   {:name "Regolo" :hosts ["api.regolo.ai"] :ids ["regolo-ai"] :where "IT" :eu true :stored "no" :trains :no :zdr :yes :source "regolo.ai/privacy"}
   {:name "GreenPT" :hosts ["api.greenpt.ai"] :ids ["greenpt"] :where "NL" :eu true :stored "unknown" :trains :no :zdr :unknown :source "greenpt.com/privacy"}
   {:name "Tensorix" :hosts ["api.tensorx.ai"] :ids ["tensorx"] :where "IE" :eu true :stored "no" :trains :no :zdr :yes :source "tensorix.ai/privacy"}
   {:name "Infercom" :hosts ["api.infercom.ai"] :ids ["infercom"] :where "LU" :eu true :stored "no" :trains :no :zdr :yes :source "infercom.ai/privacy"}
   {:name "Berget AI" :hosts ["api.berget.ai"] :ids ["berget"] :where "SE" :eu true :stored "unknown" :trains :unknown :zdr :unknown :source "berget.ai/privacy"}
   {:name "evroc" :hosts ["evroc.com"] :ids ["evroc"] :where "SE" :eu true :stored "unknown" :trains :no :zdr :unknown :source "evroc.com/legal"}
   {:name "AKI.IO" :hosts ["aki.io"] :ids ["aki-io"] :where "DE" :eu true :stored "unknown" :trains :unknown :zdr :unknown :source "aki.io/processors"}
   {:name "Inceptron" :hosts ["api.inceptron.io"] :ids ["inceptron"] :where "SE" :eu true :stored "no" :trains :no :zdr :yes :source "inceptron.io"}
   {:name "Lyceum" :hosts ["api.lyceum.technology"] :ids ["lyceum"] :where "DE" :eu true :stored "no" :trains :no :zdr :yes :source "lyceum.technology/trust"}
   {:name "Scaleway" :hosts ["api.scaleway.ai"] :ids ["scaleway"] :where "FR" :eu true :stored "no" :trains :no :zdr :yes :source "scaleway.com/legal"}
   {:name "OVHcloud" :hosts ["endpoints.kepler.ai.cloud.ovh.net"] :ids ["ovhcloud"] :where "FR" :eu true :stored "no" :trains :no :zdr :yes :source "ovhcloud.com/legal"}
   {:name "IONOS" :hosts ["inference.de-txl.ionos.com"] :ids ["ionos"] :where "DE" :eu true :stored "no" :trains :no :zdr :yes :source "ionos.com/terms"}
   {:name "STACKIT" :hosts ["model-serving.eu01.onstackit.cloud"] :ids ["stackit"] :where "DE" :eu true :stored "no" :trains :no :zdr :yes :source "stackit.com/privacy"}
   {:name "Synthetic" :hosts ["api.synthetic.new"] :ids ["synthetic"] :where "US" :stored "14 days" :trains :no :zdr :unknown :source "synthetic.new/policies"}
   {:name "Together AI" :hosts ["api.together.xyz" "api.together.ai"] :ids ["togetherai"] :where "US" :stored "yes" :trains :no :zdr :yes :source "together.ai/privacy"}
   {:name "Fireworks" :hosts ["api.fireworks.ai"] :ids ["fireworks-ai"] :where "US" :stored "no" :trains :no :zdr :yes :source "fireworks.ai/privacy-policy"}
   {:name "Groq" :hosts ["api.groq.com"] :ids ["groq"] :where "US" :eu :option :stored "up to 30 days" :trains :no :zdr :yes :source "console.groq.com/docs/your-data"}
   {:name "Cerebras" :hosts ["api.cerebras.ai"] :ids ["cerebras"] :where "US" :stored "no" :trains :no :zdr :yes :source "cerebras.ai/privacy-policy"}
   {:name "SambaNova" :hosts ["api.sambanova.ai"] :ids ["sambanova"] :where "US" :stored "no" :trains :no :zdr :yes :source "sambanova.ai/privacy-policy"}
   {:name "DeepInfra" :hosts ["api.deepinfra.com"] :ids ["deepinfra"] :where "US" :stored "no" :trains :no :zdr :yes :source "deepinfra.com/privacy"}
   {:name "Replicate" :hosts ["api.replicate.com"] :ids ["replicate"] :where "US" :stored "1 hour" :trains :unknown :zdr :no :source "replicate.com/privacy"}
   {:name "Baseten" :hosts ["inference.baseten.co" "api.baseten.co"] :ids ["baseten"] :where "US" :eu :option :stored "no" :trains :no :zdr :yes :source "baseten.co/privacy-policy"}
   {:name "Hyperbolic" :hosts ["api.hyperbolic.xyz"] :ids ["hyperbolic"] :where "US" :stored "no" :trains :no :zdr :yes :source "hyperbolic.xyz/privacy"}
   {:name "Novita AI" :hosts ["api.novita.ai"] :ids ["novita-ai"] :where "US" :stored "unknown" :trains :no :zdr :yes :source "novita.ai/legal/privacy-policy"}
   {:name "Lambda" :hosts ["api.lambdalabs.com" "api.lambda.ai"] :ids ["lambda"] :where "US" :stored "no" :trains :no :zdr :yes :source "lambda.ai/legal/privacy-policy"}
   {:name "Featherless" :hosts ["api.featherless.ai"] :ids ["featherless"] :where "US" :stored "no" :trains :no :zdr :yes :source "featherless.ai/privacy"}
   {:name "Chutes" :hosts ["chutes.ai"] :ids ["chutes"] :where "US" :stored "no" :trains :no :zdr :yes :source "chutes.ai/privacy"}
   {:name "Parasail" :hosts ["api.parasail.io"] :ids ["parasail"] :where "US" :stored "no" :trains :no :zdr :yes :source "parasail.io/legal"}
   {:name "Nscale" :hosts ["nscale.com"] :ids ["nscale"] :where "UK" :eu :option :stored "unknown" :trains :unknown :zdr :unknown :source "nscale.com/legal"}
   {:name "Cloudflare" :hosts ["api.cloudflare.com"] :ids ["cloudflare-workers-ai"] :where "US" :eu :option :stored "no" :trains :no :zdr :yes :source "developers.cloudflare.com/workers-ai/privacy"}
   {:name "Hugging Face" :router true :hosts ["router.huggingface.co" "api-inference.huggingface.co"] :ids ["huggingface"] :where "US" :stored "no" :trains :no :zdr :unknown :source "huggingface.co/privacy"}
   {:name "Modal" :hosts ["modal.direct" "modal.run"] :ids ["modal"] :where "US" :eu :option :stored "up to 7 days" :trains :no :zdr :yes :source "modal.com/legal/privacy-policy"}
   {:name "NVIDIA" :hosts ["integrate.api.nvidia.com"] :ids ["nvidia"] :where "US" :stored "unknown" :trains :unknown :zdr :no :source "build.nvidia.com"}
   {:name "Inference.net" :hosts ["inference.net"] :ids ["inference"] :where "US" :stored "no" :trains :no :zdr :yes :source "inference.net/privacy"}
   {:name "FriendliAI" :hosts ["api.friendli.ai"] :ids ["friendli"] :where "KR" :stored "no" :trains :no :zdr :yes :source "friendli.ai/privacy-policy"}
   {:name "Alibaba Cloud" :hosts ["aliyuncs.com"] :ids ["alibaba" "alibaba-cn"] :where "CN" :eu :option :stored "unknown" :trains :no :zdr :no :source "alibabacloud.com/help/model-studio"}
   {:name "Moonshot AI" :hosts ["api.moonshot.ai" "api.moonshot.cn" "api.kimi.com" "api.kimi.ai"] :ids ["moonshotai" "moonshotai-cn"] :where "CN" :stored "unknown" :trains :no :zdr :no :source "platform.moonshot.ai/docs"}
   {:name "Z.ai" :hosts ["api.z.ai" "open.bigmodel.cn"] :ids ["zai" "zhipuai"] :where "CN" :stored "unknown" :trains :unknown :zdr :no :source "docs.z.ai/legal"}
   {:name "MiniMax" :hosts ["api.minimax.io" "api.minimax.cn" "api.minimaxi.com"] :ids ["minimax" "minimax-cn"] :where "CN" :stored "unknown" :trains :unknown :zdr :no :source "minimax.io/platform/protocol"}
   {:name "ByteDance" :hosts ["volces.com" "bytepluses.com"] :ids ["volcengine" "byteplus"] :where "CN" :stored "unknown" :trains :no :zdr :unknown :source "docs.byteplus.com/modelark"}
   {:name "Baidu" :hosts ["qianfan.baidubce.com"] :ids ["qianfan"] :where "CN" :stored "unknown" :trains :unknown :zdr :no :source "cloud.baidu.com"}
   {:name "Tencent" :hosts ["tencentcloudapi.com" "cloud.tencent.com" "tencentmaas.com"] :ids ["tencent-tokenhub"] :where "CN" :stored "unknown" :trains :unknown :zdr :no :source "cloud.tencent.com"}
   {:name "StepFun" :hosts ["api.stepfun.com" "api.stepfun.ai"] :ids ["stepfun" "stepfun-ai"] :where "CN" :stored "unknown" :trains :unknown :zdr :no :source "platform.stepfun.com"}
   {:name "01.AI" :hosts ["api.lingyiwanwu.com" "api.01.ai"] :ids ["01-ai"] :where "CN" :stored "unknown" :trains :unknown :zdr :no :source "platform.lingyiwanwu.com"}
   {:name "SiliconFlow" :hosts ["api.siliconflow.com" "api.siliconflow.cn"] :ids ["siliconflow" "siliconflow-cn"] :where "CN" :stored "unknown" :trains :unknown :zdr :unknown :source "siliconflow.com/privacy"}
   {:name "AI21" :hosts ["api.ai21.com"] :ids ["ai21"] :where "IL" :stored "unknown" :trains :unknown :zdr :enterprise :source "ai21.com/privacy-policy"}
   {:name "Reka" :hosts ["api.reka.ai"] :ids ["reka"] :where "US" :stored "unknown" :trains :unknown :zdr :unknown :source "reka.ai/privacy"}
   {:name "Writer" :hosts ["api.writer.com"] :ids ["writer"] :where "US" :stored "unknown" :trains :no :zdr :enterprise :source "writer.com/legal"}
   {:name "Requesty" :router true :hosts ["requesty.ai"] :ids ["requesty"] :where "UK" :eu :option :stored "yes" :trains :no :zdr :request :source "requesty.ai/privacy"}
   {:name "Eden AI" :router true :hosts ["api.edenai.run"] :ids ["edenai"] :where "FR" :eu :option :stored "unknown" :trains :no :zdr :unknown :source "edenai.co/privacy-policy"}
   {:name "Portkey" :router true :hosts ["api.portkey.ai"] :ids ["portkey"] :where "US" :eu :option :stored "yes" :trains :no :zdr :request :source "portkey.ai/privacy-policy"}
   {:name "Vercel" :router true :hosts ["ai-gateway.vercel.sh"] :ids ["vercel"] :where "US" :stored "unknown" :trains :no :zdr :request :source "vercel.com/legal/privacy-policy"}
   {:name "Opper" :router true :hosts ["api.opper.ai"] :ids ["opper"] :where "SE" :eu :option :stored "unknown" :trains :no :zdr :unknown :source "opper.ai/privacy"}
   {:name "Venice" :hosts ["api.venice.ai"] :ids ["venice"] :where "US" :stored "no" :trains :no :zdr :yes :source "venice.ai/privacy"}
   {:name "Poe" :router true :hosts ["api.poe.com"] :ids ["poe"] :where "US" :stored "unknown" :trains :unknown :zdr :no :source "poe.com/privacy"}
])

(defn- glob-match?
  "Whether TEXT is exactly GLOB, each * there one or more of [a-z0-9-]."
  [glob text]
  (defn label-byte? [b] (or (<= 97 b 122) (<= 48 b 57) (= b 45)))
  (defn walk [g t]
    (cond (= g (length glob)) (= t (length text))
          (= (in glob g) 42)
          (do (var ok false)
            (var e t)
            (while (and (not ok) (< e (length text)) (label-byte? (in text e)))
              (++ e)
              (when (walk (inc g) e) (set ok true)))
            ok)
          (and (< t (length text)) (= (in glob g) (in text t))) (walk (inc g) (inc t))
          false))
  (walk 0 0))

(defn host-matches?
  "Whether HOST is PATTERN or under it: a suffix on a dot, or a glob whose
  * is one label's part."
  [host pattern]
  (def host (string/ascii-lower host))
  (if (string/find "*" pattern)
    (or (glob-match? pattern host)
        (truthy? (some |(glob-match? pattern (string/slice host (inc $))) (string/find-all "." host))))
    (or (= host pattern) (string/has-suffix? (string "." pattern) host))))

(defn terms-for "The provider-terms row HOST answers for, else nil." [host]
  (and (bytes? host) (find (fn [row] (some |(host-matches? host $) (row :hosts))) provider-terms)))

(def public-certificate-issuers
  ["let's encrypt" "google trust" "digicert" "sectigo" "comodo" "globalsign" "amazon" "microsoft"
   "godaddy" "starfield" "entrust" "zerossl" "identrust" "cloudflare" "ssl corporation" "certum"
   "asseco" "buypass" "harica" "actalis" "quovadis" "swisssign" "telia" "trustasia" "geant" "apple"])

(defn endpoint-facts
  "What is known of URL's connection before anything is sent there: a table
  of :host, the :proxy its requests go through (OWN, the provider's, else
  the environment's; a name and password in it left out), and :local,
  :plain or, for no URL, :error."
  [url &opt own]
  (def u (try (http/parse-url url) ([_] nil)))
  (def proxy (when u (http/proxy-taken u own)))
  (merge @{:host (get u :host)
           :proxy (when proxy (last (string/split "@" proxy)))}
         (cond (nil? u) {:error "no endpoint"}
               (provider/local-endpoint? url) {:local true}
               (u :tls) {}
               {:plain true})))

(def connection-probe-timeout "Seconds one exchange may take." 3)

(defn issuer-organization
  "The O= of an X509_NAME_oneline string, else the whole string."
  [oneline]
  (if-let [m (peg/match ~(* (thru "/O=") (<- (some (if-not "/" 1)))) oneline)] (m 0) oneline))

(defn tls-peer-facts
  "A TLS session's FACTS (http/peer-facts) as a probe keeps them: :tls the
  version, :group the key exchange, :issuer the issuing organization, and
  the certificate's :subject, :not-before, :not-after and :fingerprint."
  [facts]
  (if (dictionary? facts)
    (tabseq [[k v] :pairs {:tls (facts :version) :group (facts :group)
                           :issuer (and (facts :issuer) (issuer-organization (facts :issuer)))
                           :subject (facts :subject) :not-before (facts :not-before)
                           :not-after (facts :not-after) :fingerprint (facts :fingerprint)}
             :when v]
      k v)
    @{}))

(defn connection-probe
  "Measure the connection URL's requests take, through the provider's OWN
  proxy when it has one, sending nothing of anyone's: `endpoint-facts',
  with the handshake's (`tls-peer-facts`), :https and :cloudflare where
  there is one, or :error."
  [url &opt own]
  (def base (endpoint-facts url own))
  (def host (base :host))
  (if (some base [:error :local :plain])
    base
    (try
      (ev/with-deadline connection-probe-timeout
        (def u (http/parse-url url))
        (def r (http/open {:method "HEAD" :proxy own :url (string (u :scheme) "://" host (if (= 443 (u :port)) "" (string ":" (u :port))) "/")}))
        (def hs (or (r :headers) {}))
        (defn h [k] (or (get hs k) (get hs (string/ascii-lower k))))
        (def facts (tls-peer-facts (try (http/peer-facts r) ([_] nil))))
        (try ((r :close)) ([_] nil))
        (merge base facts {:https true
                           :cloudflare (truthy? (or (h "cf-ray") (string/find "cloudflare" (string/ascii-lower (string (or (h "server") ""))))))}))
      ([e] (merge base {:error (string e)})))))

(defn connection-label "The verdict in a word or two." [level]
  (case level :private "Private" :not-private "Not private" :unknown "Not private"
    :local "Local" :plain "Not encrypted" "Not checked yet"))

(defn connection-level-tone "Green where only us or this machine reads it, red where someone else can." [level]
  (case level :private :success :local :success :not-private :danger :unknown :danger :plain :danger nil))

(defn public-issuer? [issuer]
  (some |(string/find $ (string/ascii-lower issuer)) public-certificate-issuers))

(defn stored-phrase "What the terms' STORED says, as the start of a line." [stored]
  (cond (= stored "no") "Not kept" (= stored "unknown") "Storage unknown" (= stored "yes") "Kept"
        (= stored "no limit") "Kept with no time limit"
        (string/find "cache" stored) (string "Kept as a " stored)
        (string "Kept " stored)))

(defn- clock-date [t]
  (if-let [m (and (string? t) (peg/match ~(* (<- 4) (<- 2) (<- 2)) t))]
    (string (m 0) "-" (m 1) "-" (m 2))
    t))

(defn certificate-row
  "The peer certificate the handshake showed, as one source line: whom it
  names, until when, and the first bytes of its SHA-256 fingerprint; nil
  when the probe read none.  A no-break space holds each value to its
  label (`SHA-256', `valid', `to'): a wrap moves them together, never
  leaving a label at a line end."
  [probe]
  (when (probe :fingerprint)
    [nil (string/join (filter identity
                              [(and (probe :subject) (string "Certificate " (string/triml (probe :subject) "/")))
                               (and (probe :not-after) (string "valid\u00a0" (clock-date (probe :not-before)) " to\u00a0" (clock-date (probe :not-after))))
                               (string "SHA-256\u00a0" (string/slice (probe :fingerprint) 0 16) "…")])
                      " · ")]))

(defn connection-rows
  "The box's lines, [mark text] each: :ok measured or our own, :claim only
  the provider's word, :no exposed, nil the source line."
  [level probe terms plan]
  (def own (and terms (terms :own)))
  (def proxy (probe :proxy))
  (def cloudflare (probe :cloudflare))
  (def stored (and terms (terms :stored)))
  (def tls (probe :tls))
  # A no-break space holds a version to its name: `TLS' never ends a line
  # with `1.3' starting the next.
  (def wire (cond tls (string (string/replace "TLSv" "TLS\u00a0" tls)
                              (if (peg/find ~(+ "mlkem" "MLKEM" "MlKem" "kyber" "Kyber" "KYBER") (or (probe :group) "")) " · PQC" ""))
                  (probe :https) "HTTPS"))
  (def issuer (probe :issuer))
  (if (= level :local)
    [[:ok "Stays on your machine or network"]]
    (filter identity
            [(cond (probe :plain) [:no (string "Not encrypted: anyone on the way can read it" (if proxy (string ", proxy " proxy " among them") ""))]
                   # The proxy is what the ✗ is for: it leads, the wire to it after,
                   # `to it' held to the wire so a wrap never leaves it alone.
                   proxy [:no (string "Through proxy " proxy (if wire (string " · " wire "\u00a0to\u00a0it") ""))]
                   (nil? issuer) [:claim (string (or wire "Encryption unchecked") ", interception unchecked")]
                   (public-issuer? issuer) [:ok (string wire ", not intercepted")]
                   [:claim (string wire ", certificate from " issuer)])
             (certificate-row probe)
             [(if (and own (not cloudflare) (not proxy)) :ok :no)
              (string "Readable by "
                      (string/join (filter identity [(and cloudflare "Cloudflare")
                                                     (if terms (terms :name) (probe :host))
                                                     (and terms (terms :router) "the provider it picks")]) ", ")
                      (if terms (string " · " (terms :where)
                                        (case (terms :eu) true " · EU" :option " · EU option" ""))
                        ""))]
             (cond (nil? terms) [:no "Not on our list: storage, training and route unknown"]
                   plan [:claim (string "Your " (terms :name) " plan's terms are not on our list: storage and training unknown")]
                   [(cond (not= stored "no") :no own :ok :claim)
                    (string (stored-phrase stored) ", linked to " (if own "country and billing only" "your account")
                            (if own ""
                              (let [z (case (terms :zdr)
                                        :yes (and (not= stored "no") "ZDR available")
                                        :request "ZDR on request" :enterprise "ZDR: enterprise only" :no "no ZDR")]
                                (if z (string " (" z ")") ""))))])
             (when (and terms (not plan))
               (case (terms :trains)
                 :no nil
                 :free-tier [:no "Trained on in the free tier"]
                 :drafts [:no "Used to train draft models"]
                 [:claim "Training on your prompts: unknown"]))
             (and terms (not plan) [nil (string (terms :source) " · " provider-terms-checked)])])))

(defn connection-verdict
  "What PROBE, the connection PROVIDER's turns take, means: {:level :label
  :host :name :rows}."
  [provider probe]
  (def terms (terms-for (probe :host)))
  (def plan (and terms (not (index-of provider (terms :ids)))))
  # Behind a proxy a machine of ours is reached through someone else's.
  (def level (cond (and (probe :local) (not (probe :proxy))) :local (probe :plain) :plain (probe :error) :unchecked
                   (and terms (terms :own) (not (probe :proxy)) (not (probe :cloudflare))) :private
                   terms :not-private
                   :unknown))
  @{:level level :label (connection-label level) :host (probe :host)
    :name (or (and terms (terms :name)) (probe :host))
    :rows (connection-rows level probe terms plan)})

# -------------------------------------------------- measured once a pick

(def connection-retry-delays "Seconds before each further try when a check measured nothing." [2 5 15])
(def connection-memory-days "How long a host's measurement on disk stands in for a fresh one." 7)

(var connection-memory-path "Where measurements are kept; nil: the home's connection-checks.json." nil)

(def- memory @{})
(defn- memory-file [] (or connection-memory-path (paths/home "connection-checks.json")))

(defn connection-memory "The kept measurements: url -> [time probe]." []
  (unless (memory :read)
    (put memory :read true)
    (put memory :rows (or (try (let [d (json/decode (slurp (memory-file)))] (when (dictionary? d) d)) ([_] nil)) @{})))
  (memory :rows))

(defn remembered-probe "What URL's host measured within the memory days, with today's proxy (OWN as endpoint-facts')." [url &opt own]
  (when-let [row (get (connection-memory) url)]
    (def [t probe] row)
    (when (and (number? t) (< (- (os/time) t) (* connection-memory-days 86400)) (dictionary? probe))
      (merge (tabseq [[k v] :pairs probe] (keyword k) v) {:proxy ((endpoint-facts url own) :proxy)}))))

(defn remember-probe "Keep PROBE, a measurement that succeeded, as URL's, on disk too." [url probe]
  (def rows (connection-memory))
  (put rows url [(os/time) (tabseq [[k v] :pairs probe :when (not= k :proxy)] (string k) v)])
  (try (spit (memory-file) (json/encode rows)) ([_] nil)))

(def connection-checks "[provider model] -> verdict, or :checking while measured." @{})

(defn connection-endpoint "The URL a turn on TARGET (provider/target's answer) dials." [target]
  (def spec (get target "spec"))
  (and (dictionary? spec) (or (spec "endpoint") (spec "base_url"))))

(defn- own-proxy [target] (get-in target ["spec" "proxy"]))

(defn- reaches "Where TARGET's requests go, and how: a verdict is of this." [target]
  [(connection-endpoint target) (own-proxy target)])

(defn measure-connection
  "TARGET's verdict from a fresh exchange, trying again after each of
  RETRY-DELAYS while it fails; nil when none measured anything."
  [target retry-delays]
  (def [url own] (reaches target))
  (var verdict nil)
  (each pause [0 ;retry-delays]
    (unless verdict
      (when (pos? pause) (ev/sleep pause))
      (def probe (and url (connection-probe url own)))
      (when (and probe (not (probe :error)))
        (remember-probe url probe)
        (set verdict (connection-verdict (target "provider") probe)))))
  verdict)

(defn check-connection
  "Measure the connection TARGET's turns take, in a fiber of its own,
  unless this pick has been, at the address its provider has now; a host
  measured before colours at once.  ON-DONE is called (no arguments) when a measurement lands."
  [target &opt on-done]
  (def provider (get target "provider"))
  (def key [provider (get target "model")])
  (def seen (connection-checks key))
  (def at (reaches target))
  (when (and provider (not (get target "unconfigured"))
             (or (nil? seen) (and (dictionary? seen) (seen :at) (not= at (seen :at)))))
    (def [url own] at)
    (def kept (and url (remembered-probe url own)))
    (put connection-checks key (if kept (put (connection-verdict provider kept) :at at) :checking))
    (ev/go (fn []
             (def v (try (measure-connection target connection-retry-delays) ([_] nil)))
             (cond v (put connection-checks key (put v :at at))
                   (= :checking (connection-checks key)) (put connection-checks key nil))
             (when on-done (try (on-done) ([_] nil)))))))

(defn- verdict-now
  "TARGET's measured verdict, else what its address alone says of it."
  [target]
  (def check (connection-checks [(get target "provider") (get target "model")]))
  (if (dictionary? check) check
    (connection-verdict (get target "provider") (endpoint-facts ;(reaches target)))))

(defn- ours? "Whether only we or this machine reads what VERDICT is of." [verdict]
  (= :success (connection-level-tone (verdict :level))))

(defn connection-identity-tone
  "The footer's model name's colour for TARGET: green when private, red
  when not, nil while measured or when it could not be, and when it is
  private but one of OTHERS (side/other-readers), who may read a prompt
  too, is not."
  [target &opt others]
  (def check (connection-checks [(get target "provider") (get target "model")]))
  (when (dictionary? check)
    (unless (and (ours? check) (some |(not (ours? (verdict-now ($ 1)))) (or others [])))
      (connection-level-tone (check :level)))))

(def reader-phrases
  "What goes to each of side/other-readers, as its /privacy line starts."
  {:auxiliary "Titles and side calls go to " :reflection "The notes on each turn are written by "
   :backup "When the model fails, the whole session goes to " :decider "Prompts are judged by "})

(defn connection-dialog-rows
  "The /privacy box's rows for TARGET: [{:label :mark :mark-tone :tone :heading}],
  a line for each of OTHERS, who may read a prompt too, after its own.  WAITING heads them while TARGET itself is not
  measured; nil then when there are none."
  [target &opt others waiting]
  (def others (or others []))
  (def key [(get target "provider") (get target "model")])
  (def check (connection-checks key))
  (defn line [mark text]
    {:heading true :label text :wrap true
     :mark (case mark :ok "✓" :no "✗" :claim "?" " ")
     :mark-tone (case mark :ok :success :no :danger :claim :tool :muted)
     :tone (and (nil? mark) :muted)})
  (def seen (seq [[role t] :in others] [role t (verdict-now t)]))
  (def elsewhere (some |(not (ours? ($ 2))) seen))
  (def rows
    (seq [[role t v] :in seen]
      # NODECODE's own is private only as measured: Cloudflare may stand before it.
      (line (cond (not (ours? v)) :no (or (= :local (v :level)) (v :at)) :ok :claim)
            (string (reader-phrases role) (t "model") " · " (or (v :name) (t "provider"))
                    (if (= :plain (v :level)) ", not encrypted" "")))))
  (if (dictionary? check)
    [{:heading true :tone (connection-level-tone (check :level)) :wrap true
      # The verdict leads: it is what the box is for; a narrow box wraps
      # it at its parts, as the rows under it.
      :label (string/join [(check :label) ;(if (key 1) [(key 1)] []) (check :name)] " · ")}
     ;(seq [[mark text] :in (check :rows)]
        (line mark (if (and elsewhere (= :local (check :level)))
                     (string/replace "Stays" "The main model stays" text) text)))
     ;rows]
    (when (and waiting (not (empty? rows)))
      [{:heading true :wrap true :label waiting} ;rows])))
