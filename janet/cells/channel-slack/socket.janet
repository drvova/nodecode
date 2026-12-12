# channel-slack/socket.janet -- Slack Socket Mode: one frame read into what
# to do. Pure.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-slack (socket.lisp). Socket Mode is
# how a Slack app hears its workspace without a public address.
# apps.connections.open, called with the app-level token, answers a
# one-use wss URL; every event and slash command arrives on that socket as
# an envelope, which the app acknowledges by its id within three seconds
# or Slack sends it again. Slack refreshes the socket on its own schedule
# and says so first with a `disconnect' frame; the lap then opens a new
# one. The I/O is adapter.janet's.
#
# Actions are tuples: [:hello] [:ack ENVELOPE-ID] [:envelope TYPE PAYLOAD]
# [:reconnect REASON] [:fatal REASON].

(defn ack-frame
  "The frame that acknowledges ENVELOPE-ID."
  [envelope-id]
  @{"envelope_id" envelope-id})

(defn read-socket-frame
  "The actions one decoded Socket Mode FRAME asks for, in order. An
  envelope is acknowledged before anything reads it, whatever it holds. A
  disconnect other than link_disabled (Socket Mode turned off for the app)
  is Slack moving the socket, and the answer is a fresh one."
  [frame]
  (def type (frame "type"))
  (def id (let [v (frame "envelope_id")] (when (and (string? v) (not (empty? v))) v)))
  (cond
    (= type "hello") @[[:hello]]
    (= type "disconnect")
    (let [reason (let [r (frame "reason")] (if (string? r) r "disconnect"))]
      @[(if (= reason "link_disabled")
          [:fatal "Socket Mode is off for this app: turn it on under Socket Mode in the app's settings"]
          [:reconnect reason])])
    id (let [payload (frame "payload")]
         (if (dictionary? payload) @[[:ack id] [:envelope type payload]] @[[:ack id]]))
    @[]))
