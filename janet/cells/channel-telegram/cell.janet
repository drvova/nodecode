# channel-telegram -- Telegram for the channel kit.
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's rooms/nodecode-channel-telegram. Config:
# "channels": {"telegram": {"token_env": "TELEGRAM_BOT_TOKEN",
#                            "allowed_users": ["<your user id>"]}}
# /gateway setup telegram walks through it; /channels shows the lane.

(define-cell channel-telegram
  :section ["channels" "telegram"]
  :tool ["telegram_request"
         "One Telegram Bot API call as the channel's bot: method (default POST), path such as /setMessageReaction, an optional JSON body, an optional read path whose answer is fetched after a write. Answers {status, body[, error, state]}."
         {"type" "object"
          "properties" {"method" {"type" "string"} "path" {"type" "string"} "body" {"type" "object"}
                        "read" {"type" "string"} "timeout" {"type" "number"}}
          "required" ["path"]}
         telegram-request]
  :start (fn [cfg] (start-channel-cell "telegram" start-channel probe-channel)))
