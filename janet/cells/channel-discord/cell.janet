# channel-discord -- Discord for the channel kit.
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's rooms/nodecode-channel-discord. Make the app
# at discord.com/developers/applications (New Application; on its Bot page,
# Reset Token and copy it), then config:
# "channels": {"discord": {"bot_token_env": "DISCORD_BOT_TOKEN",
#                          "allowed_channels": ["123456789012345678"]}}
# /gateway setup discord walks through it -- its check switches Message
# Content on and makes the invite link; /channels shows the lane.

(define-cell channel-discord
  :section ["channels" "discord"]
  :tool ["discord_request"
         "One Discord REST v10 call as the channel's bot: method (GET, POST, PUT, PATCH or DELETE), path such as /channels/<id>/messages?limit=20, an optional JSON body, an optional read path whose answer is fetched after a write (a reaction, pin, overwrite, role or ban is read back unasked). Answers {status, body[, error, state]}."
         {"type" "object"
          "properties" {"method" {"type" "string"} "path" {"type" "string"} "body" {"type" "object"}
                        "read" {"type" "string"} "timeout" {"type" "number"}}
          "required" ["path"]}
         discord-request]
  :start (fn [cfg] (start-channel-cell "discord" start-channel probe-channel)))
