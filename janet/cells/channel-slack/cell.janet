# channel-slack -- Slack for the channel kit.
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's rooms/nodecode-channel-slack. Make the app
# from manifest.json (Socket Mode, the bot user, the scopes, the events and
# the /nodecode command), then config:
# "channels": {"slack": {"bot_token_env": "SLACK_BOT_TOKEN",
#                        "app_token_env": "SLACK_APP_TOKEN",
#                        "allowed_users": ["U0123ABCD"]}}
# /gateway setup slack walks through it; /channels shows the lane.

(define-cell channel-slack
  :section ["channels" "slack"]
  :tool ["slack_request"
         "One Slack Web API call as the channel's bot: method (GET for a read, its arguments in the path's query; POST for a write), path such as /reactions.add, an optional JSON body, an optional read path whose answer is fetched after a write. Answers {status, body[, error, state]}."
         {"type" "object"
          "properties" {"method" {"type" "string"} "path" {"type" "string"} "body" {"type" "object"}
                        "read" {"type" "string"} "timeout" {"type" "number"}}
          "required" ["path"]}
         slack-request]
  :start (fn [cfg] (start-channel-cell "slack" start-channel probe-channel)))
