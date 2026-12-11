;;;; mcp.lisp --- `nodecode mcp': the organism as a Model Context Protocol
;;;; server on stdio. Evolved package.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Claude Code, Codex, Cline and every other agent that speaks the Model
;;;; Context Protocol spawns an MCP server as a process reading JSON-RPC 2.0
;;;; one message a line on its stdin and writing one answer a line on its
;;;; stdout (modelcontextprotocol.io, protocol version 2024-11-05). `nodecode
;;;; mcp' is that process. One tool is advertised: `evaluate-in-nodecode',
;;;; whose argument is a prompt. The call becomes a start_turn on a fresh
;;;; gateway session the server owns for the life of the stdio pipe; the
;;;; session's final assistant message answers the call. Through this seam a
;;;; harness that has its own model asks nodecode's organism to do the work
;;;; nodecode's layer and model already knows -- the cells, the kept
;;;; definitions, the layer under ~/.nodecode/cells/ -- without the harness
;;;; re-learning them.
;;;;
;;;; Like `nodecode rpc' and `nodecode acp', this process carries no second
;;;; engine. It finds the organism serving the store, or starts one it fronts
;;;; (FRONT-ORGANISM, src/organism/launch.lisp), presents the operator token,
;;;; opens one gateway session for the pipe and subscribes to it. Facts the
;;;; subscription carries are folded here (not forwarded to stdout as rpc.lisp
;;;; does): assistant-message text is accumulated, and turn.completed /
;;;; turn.failed / turn.cancelled answer the MCP request that started the
;;;; turn. Nothing but JSON-RPC answers reaches stdout; the loaders, the
;;;; organism's own output and this shell's errors go to stderr.
;;;;
;;;; Session lifetime is the stdio pipe's: the shell mints one session on
;;;; attach and lets it go when stdin ends. An MCP server that would outlive
;;;; several clients belongs behind a gateway route, not here; `nodecode mcp'
;;;; is the per-client process every MCP host expects.
;;;;
;;;; The wire: initialize, tools/list, tools/call (and shutdown) answer by
;;;; the MCP spec; everything else is JSON-RPC's own -32601 (method not
;;;; found) or -32602 (invalid params). A tool call that the gateway refuses
;;;; (session gone, provider error, usage over) answers with isError true
;;;; and the gateway's own words as the content; a hard transport failure is
;;;; a JSON-RPC -32603 (internal error).
;;;;
;;;; The invariants the Lean sketch at .scratch/McpServer.lean holds are:
;;;; session isolation (the one owned session only), kernel-floor preservation
;;;; (eval goes through the same seam the TUI's does, no alternate path),
;;;; wire pairing (gateway-minted ids never land blank in the journal), budget
;;;; composition (retry ladder unchanged -- MCP adds no retry axis), and
;;;; credential non-leak (the tool metadata is a literal constant with no
;;;; splice from RESOLVE-PROVIDER-CREDENTIAL).

(in-package #:nodecode.evolved)

(defparameter +mcp-protocol-version+ "2024-11-05"
  "The MCP protocol revision this server speaks. Clients negotiate down; a
newer client's initialize that names a later revision is answered with this
one and continues.")

(defparameter +mcp-server-name+ "nodecode"
  "The server name an MCP client reads from the initialize response.")

(defparameter *mcp-attach-seconds* 30
  "How long the shell looks for an organism serving its store, and waits for
that gateway's handshake, before it gives up.")

(defparameter *mcp-turn-seconds* 1800
  "How long one tools/call may wait for its turn to end before the server
cancels the turn and answers the call with isError. 30 minutes: the ladder
bound in proofs/RetryLadder.lean leaves room.")

;;; --- the one tool -----------------------------------------------------------

(defparameter *mcp-evaluate-tool*
  (json-object
   "name" "evaluate-in-nodecode"
   "description" (format nil
     "Ask the running nodecode organism a prompt. Its model receives the ~
      prompt, may evaluate Lisp in the running program, run tools, or write ~
      definitions to its layer, and the final assistant message answers this ~
      call. Use for research across the organism's accumulated cells and ~
      kept definitions, not for one-shot Lisp evaluation (which is a side ~
      effect inside the turn).")
   "inputSchema"
   (json-object
    "type" "object"
    "properties" (json-object
                  "prompt" (json-object
                            "type" "string"
                            "description" "What to ask the organism. One or several lines; long prompts are fine."))
    "required" (vector "prompt")))
  "The single tool this server exposes, as the tools/list response carries
it. A literal constant: no splice from a credential tier, no runtime format
over any value RESOLVE-PROVIDER-CREDENTIAL answers.")

;;; --- agent + wire primitives ------------------------------------------------

(defstruct (mcp-agent (:copier nil))
  "One MCP client's session with the organism."
  (output *standard-output*)
  (output-lock (bt2:make-lock :name "mcp-output") :read-only t)
  (state-lock (bt2:make-lock :name "mcp-state") :read-only t)
  (port nil)
  (token nil)
  (session-id "" :type string)
  (ws nil)
  (attached nil)
  ;; The initialize handshake has to complete before the first tools/call: the
  ;; INITIALIZED flag opens the gate.
  (initialized nil)
  ;; One tools/call in flight: (:id RPC-ID :command COMMAND-ID :turn TURN-ID
  ;; :said TEXT :reasoning TEXT :started BOOL).
  (call nil)
  (ready (bt2:make-semaphore :name "mcp-attached") :read-only t)
  (done (bt2:make-semaphore :name "mcp-done") :read-only t)
  (outcome nil))

(nlk:access (agent mcp-agent))

(defun mcp-write (agent object)
  "One JSON-RPC message, OBJECT, to the client: one line on stdout."
  (let ((text (encode-json-object object)))
    (handler-case (bt2:with-lock-held (agent.output-lock)
                    (write-line text agent.output)
                    (finish-output agent.output))
      (error (condition) (mcp-end agent (format nil "stdout: ~a" condition))))))

(defun mcp-respond (agent id result)
  "Answer request ID with RESULT (an object). An MCP result is never NIL."
  (mcp-write agent (json-object "jsonrpc" "2.0" "id" id "result" result)))

(defun mcp-respond-error (agent id code message)
  "Answer request ID with the JSON-RPC error CODE, MESSAGE."
  (mcp-write agent (json-object "jsonrpc" "2.0"
                                "id" (if (null id) :null id)
                                "error" (json-object "code" code "message" message))))

(defun mcp-end (agent why)
  "End AGENT: WHY is :EOF (stdin closed) or the reason it could not go on."
  (bt2:with-lock-held (agent.state-lock)
    (unless agent.outcome
      (setf agent.outcome why)
      (bt2:signal-semaphore agent.done))))

(defun mcp-tool-text (text &key is-error)
  "An MCP tools/call result carrying TEXT as its one content item. IS-ERROR
says the call failed (the error is in TEXT, not a JSON-RPC error)."
  (json-object "content" (vector (json-object "type" "text" "text" (or text "")))
               :when is-error "isError" t))

;;; --- gateway attach ---------------------------------------------------------

(defun mcp-send-command (agent object)
  "Send OBJECT (a client_command frame's command) to the gateway. OBJECT is
the hash-table a shell's own sender built: command_id, correlation_id,
session_id are set already, and the whole thing goes through
ENCODE-CLIENT-COMMAND like rpc.lisp's does."
  (let ((command (nlk::decode-command object)))
    (handler-case (wsd:send agent.ws (nlk:encode-client-command command))
      (error (condition) (mcp-end agent (format nil "gateway send: ~a" condition))))))

(defun mcp-mint-command-id ()
  "A fresh command_id, matching nodecode.kernel:MAKE-DURABLE-ID's shape."
  (nlk:make-durable-id "command"))

(defun mcp-start-turn (agent prompt-text)
  "Send a start_turn for PROMPT-TEXT in this agent's session, with a fresh
command_id. => the command id."
  (let ((command-id (mcp-mint-command-id)))
    (mcp-send-command agent
      (json-object "type" "start_turn"
                   "command_id" command-id
                   "correlation_id" command-id
                   "session_id" agent.session-id
                   "request" (json-object "prompt" prompt-text)))
    command-id))

(defun mcp-cancel-turn (agent turn-id)
  "Cancel TURN-ID in this agent's session (best-effort; errors are swallowed
because the call that waits on it is about to give up anyway)."
  (when turn-id
    (ignore-errors
      (let ((command-id (mcp-mint-command-id)))
        (mcp-send-command agent
          (json-object "type" "cancel_turn"
                       "command_id" command-id
                       "correlation_id" command-id
                       "session_id" agent.session-id
                       "turn_id" turn-id))))))

;;; --- gateway fact handling --------------------------------------------------

(defun mcp-message-text (message)
  "Fold MESSAGE's content into its text. Mirrors acp.lisp:acp-message-text's
contract: a string is itself; an array of content blocks has the text of each
`text' block concatenated with newlines; anything else is empty."
  (cond ((stringp message) message)
        ((vectorp message)
         (with-output-to-string (out)
           (loop for block across message
                 for kind = (and (hash-table-p block) (gethash "type" block))
                 for first = t then nil
                 when (equal kind "text")
                   do (unless first (write-char #\Newline out))
                      (write-string (or (gethash "text" block) "") out))))
        (t "")))

(defun mcp-on-fact (agent fact)
  "One fact from the subscribed session. Facts that belong to the in-flight
call's turn (the start_turn whose command_id this fact's envelope names, or a
later fact that carries the same turn_id) are folded onto the call's running
text. turn.completed / turn.failed / turn.cancelled answer the call."
  (let* ((kind (json-value fact :string "event" "type"))
         (payload (json-value fact :object "event" "payload"))
         (fact-turn (json-value fact :string "turn_id"))
         (fact-command (json-value fact :string "event" "metadata" "command_id")))
    (bt2:with-lock-held (agent.state-lock)
      (let ((call agent.call))
        (when call
          (cond
            ;; A turn.started whose command_id matches binds the turn to this call.
            ((and (equal kind "turn.started")
                  (null (getf call :turn))
                  fact-command
                  (equal fact-command (getf call :command)))
             (setf (getf (mcp-agent-call agent) :turn) fact-turn))
            ;; Later facts need the turn_id to match.
            ((and (getf call :turn) fact-turn (equal fact-turn (getf call :turn)))
             (cond
               ((equal kind "turn.assistant_message_completed")
                (let* ((message (json-value payload :object "message"))
                       (said (mcp-message-text (json-value message :any "content")))
                       (reasoning (or (json-value message :string "reasoning_content") "")))
                  (setf (getf (mcp-agent-call agent) :said)
                        (concatenate 'string (getf call :said "") said))
                  (when (plusp (length reasoning))
                    (setf (getf (mcp-agent-call agent) :reasoning)
                          (concatenate 'string (getf call :reasoning "") reasoning)))))
               ((member kind '("turn.completed" "turn.failed" "turn.cancelled")
                        :test #'equal)
                (let ((call (shiftf (mcp-agent-call agent) nil)))
                  (bt2:release-lock agent.state-lock)
                  (unwind-protect (mcp-turn-ended agent call kind payload)
                    (bt2:acquire-lock agent.state-lock))))))))))))

(defun mcp-turn-ended (agent call kind payload)
  "The call's turn ended: answer the MCP request. KIND is one of
turn.completed, turn.failed, turn.cancelled."
  (let ((id (getf call :id))
        (said (getf call :said "")))
    (cond
      ((equal kind "turn.completed")
       (mcp-respond agent id (mcp-tool-text said)))
      ((equal kind "turn.cancelled")
       (mcp-respond agent id (mcp-tool-text
                              (if (plusp (length said))
                                  (format nil "~a~%~%[the turn was cancelled before it completed]" said)
                                  "the turn was cancelled before it produced any output")
                              :is-error t)))
      (t ;; turn.failed
       (let ((detail (or (json-value payload :text "detail")
                         (json-value payload :text "message")
                         "the turn failed")))
         (mcp-respond agent id
                      (mcp-tool-text
                       (if (plusp (length said))
                           (format nil "~a~%~%[the turn failed: ~a]" said detail)
                           (format nil "the turn failed: ~a" detail))
                       :is-error t)))))))

(defun mcp-on-sync-message (agent message)
  "One sync frame from the gateway. The handshake is answered here; projection
frames are read for their session_stream_event facts, which MCP-ON-FACT
folds; everything else -- resumed accumulated replays included -- is read
quietly (an MCP session begins fresh, so the replay is empty)."
  (handler-case
      (let ((frame (nlk:decode-sync-message message)))
        (case (nlk:sync-message-type frame)
          (:gateway-connect-challenge
           (answer-gateway-challenge agent.ws (nlk:sync-message-payload frame) "mcp" agent.token))
          (:gateway-connect-ack
           (setf agent.attached t)
           (send-subscribe agent.ws (list (list agent.session-id)))
           (bt2:signal-semaphore agent.ready))
          (:gateway-connect-rejected
           (mcp-end agent (or (gethash "message" (nlk:sync-message-payload frame))
                              "the gateway refused the connection")))
          (:projection
           (let* ((payload (nlk:sync-message-payload frame))
                  (type (gethash "type" payload)))
             (cond
               ((equal type "session_stream_event")
                (let ((inner (or (gethash "frame" payload) payload)))
                  (when-let (event (json-value inner :any "event"))
                    (ignore-errors
                      (mcp-on-fact agent (json-object "turn_id" (json-value event :text "turn_id")
                                                      "event" event))))))
               ((equal type "session_stream_resumed")
                ;; A fresh session's replay has no facts; skip quietly.
                nil))))))
    (error (condition)
      (mcp-end agent (format nil "gateway frame: ~a" condition)))))

;;; --- MCP method dispatch ----------------------------------------------------

(defun mcp-handle-initialize (agent id params)
  "Answer initialize with the server's capabilities, name and version."
  (declare (ignore params))
  (mcp-respond agent id
    (json-object
     "protocolVersion" +mcp-protocol-version+
     "capabilities" (json-object
                     "tools" (json-object "listChanged" nil))
     "serverInfo" (json-object
                   "name" +mcp-server-name+
                   "version" (or (ignore-errors (effective-label)) "unknown")))))

(defun mcp-handle-initialized (agent)
  "notifications/initialized has no response; we open the gate for tools/call."
  (bt2:with-lock-held (agent.state-lock)
    (setf agent.initialized t)))

(defun mcp-handle-tools-list (agent id)
  "Answer tools/list with the single tool this server exposes."
  (mcp-respond agent id (json-object "tools" (vector *mcp-evaluate-tool*))))

(defun mcp-handle-tools-call (agent id params)
  "Answer tools/call: craft a start_turn for the prompt argument, record the
call so MCP-ON-FACT can answer it once the turn ends."
  (unless agent.initialized
    (mcp-respond-error agent id -32002
                       "notifications/initialized has not been received; initialize first")
    (return-from mcp-handle-tools-call))
  (let ((name (json-value params :text "name"))
        (arguments (json-value params :any "arguments")))
    (unless (equal name "evaluate-in-nodecode")
      (mcp-respond-error agent id -32602 (format nil "no tool is named ~s" (or name "")))
      (return-from mcp-handle-tools-call))
    (unless (hash-table-p arguments)
      (mcp-respond-error agent id -32602 "arguments must be an object with a prompt field")
      (return-from mcp-handle-tools-call))
    (let ((prompt (json-value arguments :text "prompt")))
      (unless (and prompt (plusp (length prompt)))
        (mcp-respond-error agent id -32602 "arguments.prompt must be a non-empty string")
        (return-from mcp-handle-tools-call))
      ;; One call at a time: if another is in flight, refuse this one with -32002
      ;; (server not ready in that sense). An MCP client issuing concurrent
      ;; tools/call's to the same server is rare; this keeps the semantics simple.
      (bt2:with-lock-held (agent.state-lock)
        (when agent.call
          (mcp-respond-error agent id -32002
                             "a previous tools/call is still running; wait for it to complete")
          (return-from mcp-handle-tools-call))
        (let ((command-id (mcp-start-turn agent prompt)))
          (setf agent.call (list :id id :command command-id :turn nil :said "" :reasoning ""))))
      ;; The call is answered asynchronously from MCP-TURN-ENDED when the
      ;; turn.* fact lands. We also set a wall-clock cap in a spawned thread
      ;; so a runaway turn does not stall the MCP pipe past *MCP-TURN-SECONDS*.
      (spawn "mcp-turn-deadline"
        (sleep *mcp-turn-seconds*)
        (bt2:with-lock-held (agent.state-lock)
          (let ((call agent.call))
            (when (and call (equal (getf call :id) id))
              (mcp-cancel-turn agent (getf call :turn)))))))))

(defun mcp-handle-shutdown (agent id)
  "Answer shutdown with null; subsequent notifications are ignored and the
input loop ends when stdin closes."
  (mcp-respond agent id :null)
  (mcp-end agent "shutdown received"))

(defun mcp-dispatch (agent message)
  "One incoming JSON-RPC message, MESSAGE already decoded as a hash-table."
  (let* ((id (json-value message :any "id"))
         (method (json-value message :text "method"))
         (params (json-value message :any "params")))
    (cond
      ((null method)
       ;; A response or notification without a method: a client talking back to a
       ;; request we sent. We send no requests, so this is spurious; ignore.
       nil)
      ((equal method "initialize")
       (mcp-handle-initialize agent id params))
      ((equal method "notifications/initialized")
       (mcp-handle-initialized agent))
      ((equal method "tools/list")
       (mcp-handle-tools-list agent id))
      ((equal method "tools/call")
       (mcp-handle-tools-call agent id params))
      ((equal method "shutdown")
       (mcp-handle-shutdown agent id))
      ((equal method "ping")
       ;; MCP ping: empty result.
       (mcp-respond agent id (make-hash-table :test #'equal)))
      ((and (null id) (uiop:string-prefix-p "notifications/" method))
       ;; Any notification we do not implement is silently accepted.
       nil)
      (t
       (mcp-respond-error agent id -32601 (format nil "method not found: ~a" method))))))

;;; --- lifecycle --------------------------------------------------------------

(define-error mcp-gateway-unreached (error) (port why)
  (:report "cannot reach the gateway on port ~d: ~a" port why)
  (:documentation "Nothing answered as a gateway on PORT before this MCP shell
attached."))

(defun run-mcp (&key port token session-id (input *standard-input*) (output *standard-output*) on-end)
  "Attach to the gateway at PORT as SESSION-ID's shell and translate MCP
JSON-RPC messages on INPUT into gateway commands, carrying session facts back
as MCP tools/call answers on OUTPUT. Returns the outcome (:EOF when stdin
ended, otherwise the reason the shell let go)."
  (handler-case (ensure-gateway-session session-id port token)
    ((or usocket:socket-error stream-error) (condition)
      (error 'mcp-gateway-unreached :port port :why condition)))
  (let* ((ws (gateway-client port token))
         (agent (make-mcp-agent :output output :port port :token token
                                :session-id session-id :ws ws)))
    (wsd:on :message ws
            (lambda (message)
              (if agent.attached
                  (mcp-on-sync-message agent message)
                  (mcp-on-sync-message agent message))))
    (wsd:on :close ws
            (lambda (&key reason &allow-other-keys)
              (let ((why (format nil "the gateway closed the connection~@[: ~a~]"
                                 (and (plusp (length reason)) reason))))
                (mcp-end agent (if agent.attached why
                                   (make-condition 'mcp-gateway-unreached
                                                   :port port :why why))))))
    (with-cleanup ((ignore-errors (nlk:sever-websocket ws)))
      (handler-case (wsd:start-connection ws)
        (error (condition)
          (mcp-end agent (make-condition 'mcp-gateway-unreached :port port :why condition))))
      (bt2:wait-on-semaphore agent.ready :timeout *mcp-attach-seconds*)
      (unless (or agent.attached agent.outcome)
        (mcp-end agent "the gateway never answered the handshake"))
      (when (typep agent.outcome 'mcp-gateway-unreached)
        (error agent.outcome))
      (when agent.attached
        (spawn "mcp-input"
          (loop for line = (handler-case (read-line input nil nil)
                             (error (condition) (mcp-end agent (format nil "stdin: ~a" condition)) nil))
                while (and line (null agent.outcome))
                do (let ((text (string-trim '(#\Space #\Tab #\Return) line)))
                     (when (plusp (length text))
                       (handler-case
                           (let ((message (nlk:decode-json text)))
                             (if (hash-table-p message)
                                 (mcp-dispatch agent message)
                                 (mcp-respond-error agent nil -32700
                                                    "parse error: JSON-RPC message must be an object")))
                         (error (condition)
                           (mcp-respond-error agent nil -32700
                                              (format nil "parse error: ~a" condition))))))
                finally (mcp-end agent :eof))))
      ;; Parked for the connection's life, a ping each idle beat so the
      ;; gateway's read timeout never takes a quiet client for a dead one.
      (loop until (bt2:wait-on-semaphore agent.done :timeout *sync-keepalive-seconds*)
            do (handler-case (wsd:send-ping ws)
                 (error (condition)
                   (mcp-end agent (format nil "the gateway is gone: ~a" condition)))))
      (when on-end (funcall on-end agent.outcome))
      agent.outcome)))

(defun mcp-main (store-path)
  "`nodecode mcp': attach to the organism serving STORE-PATH, or start one
this shell fronts, mint a fresh gateway session for the pipe, and carry MCP
JSON-RPC both ways (RUN-MCP). Exits 0 when stdin ends; signals the reason
when the gateway lets go first. Stdout is the MCP client's -- loaders, the
organism's output, and this process's errors go to stderr."
  (let* ((path (merge-pathnames (or store-path nlk::*default-store-path*)))
         (output *standard-output*)
         (*standard-output* *error-output*))
    (let ((deadline (deadline-after *mcp-attach-seconds*))
          (session-id (fresh-session-id))
          (outcome nil))
      (with-cleanup ((stop-front :why (and (eq outcome :eof) "quit")))
        (loop
          (let ((port (or (store-organism-port path deadline)
                          (error "no organism serves ~a" (namestring path)))))
            (handler-case
                (return (setf outcome (run-mcp :port port
                                               :token (gateway-configured-operator-token)
                                               :session-id session-id
                                               :output output
                                               :on-end (lambda (why)
                                                         (when (eq why :eof)
                                                           (tell-front "quit"))))))
              (mcp-gateway-unreached (condition)
                (when (>= (get-internal-real-time) deadline)
                  (error "no organism serves ~a: ~a" (namestring path) condition))
                (sleep 0.05))))))
      (unless (eq outcome :eof)
        (error "~a" outcome))
      (uiop:finish-outputs)
      (uiop:quit 0 nil))))
