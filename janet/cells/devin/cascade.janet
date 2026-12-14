# cascade.janet -- the Cascade messages Devin's API server speaks.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-devin in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi (see NOTICE): the field numbers of
# catalog/src/discovery/devin-proto.ts.  The codec, the Connect envelope and
# gzip are the kit's own (pb/...).  Pure transforms.
#
# Encoding follows omp's codec byte for byte: fields go out in the order the
# descriptor lists them (not by number), a proto3 scalar at its default is
# left out, a sub-message is written whenever it is present, and a repeated
# enum is packed.  The readers take the last occurrence of a singular field
# and refuse a wire type the descriptor does not name.

# ------------------------------------------------------ Cascade messages
# Field numbers and descriptor order from devin-proto.ts; only the fields
# omp sets or reads are carried.

(def chat-source-user "ChatMessageSource.USER" 1)
(def chat-source-system "ChatMessageSource.SYSTEM: the assistant's turn" 2)
(def chat-source-tool "ChatMessageSource.TOOL" 4)
(def request-type-cascade "ChatMessageRequestType.CASCADE" 5)
(def planner-mode-default "ConversationalPlannerMode.DEFAULT" 1)
(def cache-control-ephemeral "CacheControlType.EPHEMERAL" 1)
(def stop-reason-max-tokens "StopReason.MAX_TOKENS" 3)

(defn encode-metadata
  "exa.codeium_common_pb.Metadata."
  [&named ide-name ide-version ide-type extension-name extension-version
   api-key locale os user-jwt supported-model-displays]
  (pb/cat
    (pb/str 1 ide-name)
    (pb/str 7 ide-version)
    (pb/str 28 ide-type)
    (pb/str 12 extension-name)
    (pb/str 2 extension-version)
    (pb/str 3 api-key)
    (pb/str 4 locale)
    (pb/str 5 os)
    (pb/str 21 user-jwt)
    (pb/packed 30 supported-model-displays)))

(defn encode-image "exa.codeium_common_pb.ImageData." [base64 mime-type]
  (pb/cat
    (pb/str 1 base64)
    (pb/str 2 mime-type)))

(defn encode-tool-call "exa.codeium_common_pb.ChatToolCall." [id name arguments]
  (pb/cat
    (pb/str 1 id)
    (pb/str 2 name)
    (pb/str 3 arguments)))

(defn encode-chat-prompt
  "exa.chat_pb.ChatMessagePrompt: TOOL-CALLS and IMAGES are encoded messages."
  [&named message-id source prompt-text tool-calls tool-call-id tool-result-is-error images thinking signature]
  (pb/cat
    (pb/str 1 message-id)
    (pb/int 2 source)
    (pb/str 3 prompt-text)
    (pb/msgs 6 tool-calls)
    (pb/str 7 tool-call-id)
    (pb/bool 9 tool-result-is-error)
    (pb/msgs 10 images)
    (pb/str 11 thinking)
    (pb/str 12 signature)))

(defn encode-tool-definition "exa.chat_pb.ChatToolDefinition." [name description schema-json &opt strict]
  (pb/cat
    (pb/str 1 name)
    (pb/str 2 description)
    (pb/str 3 schema-json)
    (pb/bool 12 strict)))

(defn encode-tool-choice "exa.chat_pb.ChatToolChoice, its oneof on option_name." [option-name]
  (pb/cat
    (pb/str* 1 option-name)))

(defn encode-cache-options "exa.chat_pb.PromptCacheOptions." [type]
  (pb/cat
    (pb/int 1 type)))

(defn encode-completion-configuration
  "exa.codeium_common_pb.CompletionConfiguration."
  [&named completions max-tokens max-newlines temperature first-temperature top-k top-p
   stop-patterns fim-eot-threshold]
  (pb/cat
    (pb/int 1 (or completions 1))
    (pb/int 2 max-tokens)
    (pb/int 3 max-newlines)
    (pb/double 5 temperature)
    (pb/double 6 first-temperature)
    (pb/int 7 top-k)
    (pb/double 8 top-p)
    (pb/strs 9 stop-patterns)
    (pb/double 11 fim-eot-threshold)))

(defn encode-chat-request
  "exa.api_server_pb.GetChatMessageRequest: METADATA, CONFIGURATION,
  TOOL-CHOICE and SYSTEM-CACHE-OPTIONS encoded messages, PROMPTS and TOOLS
  lists of them."
  [&named metadata prompt-text prompts chat-model-uid request-type configuration tools
   disable-parallel-tool-calls tool-choice system-cache-options cascade-id planner-mode
   execution-id model-assignment-jwt]
  (pb/cat
    (pb/msg 1 metadata)
    (pb/str 2 prompt-text)
    (pb/msgs 3 prompts)
    (pb/str 21 chat-model-uid)
    (pb/int 7 request-type)
    (pb/msg 8 configuration)
    (pb/msgs 10 tools)
    (pb/bool 11 disable-parallel-tool-calls)
    (pb/msg 12 tool-choice)
    (pb/msg 13 system-cache-options)
    (pb/str 16 cascade-id)
    (pb/int 20 planner-mode)
    (pb/str 22 execution-id)
    (pb/str* 26 model-assignment-jwt)))

(defn encode-metadata-request
  "exa.auth_pb.GetUserJwtRequest and exa.api_server_pb.GetCliModelConfigsRequest:
  the metadata alone, as field 1."
  [metadata]
  (pb/cat
    (pb/msg 1 metadata)))

(defn encode-assign-model-request
  "exa.api_server_pb.AssignModelRequest: PROMPT an encoded ChatMessagePrompt or nil."
  [&named metadata router-uid cascade-id prompt-text]
  (pb/cat
    (pb/msg 1 metadata)
    (pb/str 2 router-uid)
    (pb/str 3 cascade-id)
    (pb/msg 5 prompt-text)))

(defn decode-tool-call "exa.codeium_common_pb.ChatToolCall." [m]
  @{:id (pb/text* m 1) :name (pb/text* m 2) :arguments (pb/text* m 3)})

(defn decode-chat-response
  "exa.api_server_pb.GetChatMessageResponse, the fields omp folds."
  [bytes]
  (def m (pb/decode bytes))
  (def usage (pb/sub m 7))
  @{:message-id (pb/text* m 1)
    :delta-text (pb/text* m 3)
    :stop-reason (pb/int32 m 5)
    :tool-calls (map decode-tool-call (pb/subs m 6))
    # exa.codeium_common_pb.ModelUsageStats
    :usage (when usage @{:input (pb/uint usage 2) :output (pb/uint usage 3)
                         :cache-write (pb/uint usage 4) :cache-read (pb/uint usage 5)})
    :delta-thinking (pb/text* m 9)
    :delta-signature (pb/text* m 10)
    :credit-cost (pb/int32 m 14)
    :committed-credit-cost (pb/int32 m 18)
    :committed-acu-cost (pb/double-value m 22)
    :actual-model-uid (pb/text m 23)})

(defn decode-user-jwt-response
  "exa.auth_pb.GetUserJwtResponse: [USER-JWT CUSTOM-API-SERVER-URL]."
  [bytes]
  (def m (pb/decode bytes))
  [(pb/text* m 1) (pb/text* m 2)])

(defn decode-assign-model-response
  "exa.api_server_pb.AssignModelResponse: [ASSIGNMENT-JWT MODEL-UID], nil
  when it carries no assignment."
  [bytes]
  (when-let [a (pb/sub (pb/decode bytes) 1)]
    [(pb/text* a 1) (pb/text* a 2)]))

(defn decode-model-config
  "exa.codeium_common_pb.ClientModelConfig, the fields omp's discovery reads."
  [m]
  (def info (pb/sub m 23))
  (def family (pb/sub m 30))
  @{:label (pb/text* m 1)
    :model-uid (pb/text* m 22)
    :disabled (pb/flag m 4)
    :supports-images (pb/flag m 5)
    :max-tokens (pb/int32 m 18)
    :description (pb/text m 27)
    :is-default-in-family (pb/flag m 31)
    # exa.codeium_common_pb.ModelInfo
    :info (when info
            (def features (pb/sub info 6))
            @{:max-output-tokens (pb/int32 info 13)
              :harness-uids (pb/texts info 20)
              :display-option (pb/int32 info 22)
              :model-router (pb/flag info 25)
              # exa.codeium_common_pb.ModelFeatures, nil when absent
              :features (when features
                          @{:images (pb/flag features 11)
                            :tool-calls (pb/flag features 12)
                            :parallel-tool-calls (pb/flag features 21)
                            :thinking (pb/flag features 15)})})
    # exa.codeium_common_pb.ModelFamilyMetadata
    :family (when family
              @{:label (pb/text* family 1)
                :entries (seq [e :in (pb/subs family 2)]
                           (def v (pb/sub e 2))
                           @{:key (pb/text* e 1)
                             :value (when v @{:order (pb/int32 v 1) :name (pb/text* v 2)})})
                :is-default (pb/flag family 3)})
    # exa.codeium_common_pb.ModelDimension
    :dimensions (seq [d :in (pb/subs m 32)]
                  @{:label (pb/text* d 1) :value (pb/float-value d 2)
                    :denominator (pb/text* d 3) :kind (pb/int32 d 6)})})

(defn decode-model-configs-response
  "exa.api_server_pb.GetCliModelConfigsResponse: its client model configs."
  [bytes]
  (map decode-model-config (pb/subs (pb/decode bytes) 1)))
