# channel-discord/marks.janet -- the card's marks: the bot's own emojis.
#
# An application owns emojis of its own, which its bot may use in any
# server without the server holding them. A card's tick, its running
# spinner and its stopped cross are three of them, uploaded from emoji/
# beside this cell's files once and listed thereafter; until they are held
# (or when Discord refuses them) a card keeps the kit's text marks.
#
# SPDX-License-Identifier: MIT

(def card-mark-emojis
  "Each card mark, the application emoji that draws it, and its image
  under emoji/ in this cell's folder."
  [[:done "nc_done" "nc_done.png"]
   [:running "nc_running" "nc_running.gif"]
   [:stopped "nc_stopped" "nc_stopped.png"]])

(def card-mark-dir
  "The folder the marks' images sit in: emoji/ beside this cell's files."
  (util/path-join (get (dyn :nc/cell) :dir ".") "emoji"))

(defn application-emojis-plan
  "GET /applications/<id>/emojis: the emojis the application owns, as
  {\"items\": [...]}. Retried."
  [application-id &named timeout-seconds]
  (rest-plan "GET" (string "/applications/" application-id "/emojis") "list_emojis" true timeout-seconds))

(defn create-application-emoji-plan
  "POST /applications/<id>/emojis: the image at PATH as the application's
  emoji NAME, a data URI of its bytes. Not retried: a create that landed
  and lost its answer would make a second."
  [application-id name path &named timeout-seconds]
  (def kind (string/ascii-lower (last (string/split "." path))))
  (rest-plan "POST" (string "/applications/" application-id "/emojis") "create_emoji" false timeout-seconds
             @{"name" name
               "image" (string "data:image/" kind ";base64," (util/base64-encode (slurp path)))}))

(defn emoji-spelling
  "How a message writes EMOJI, an emoji object: <:name:id>, <a:name:id>
  when it is animated."
  [emoji]
  (string "<" (if (emoji "animated") "a" "") ":" (emoji "name") ":" (emoji "id") ">"))

(defn ensure-card-marks
  "Give card-marks the application's emojis for a card's marks, uploading
  those it does not hold yet, through EXECUTOR for APPLICATION-ID. A mark
  the application cannot have keeps its text, and says why once. The
  marks it holds."
  [executor application-id]
  (def listed (execute-plan executor (application-emojis-plan application-id)))
  (if (not (listed :ok))
    (eprint "discord: could not list the application's emojis (" (listed :error) "); a card's marks stay text")
    (let [held (or (get-in listed [:body "items"]) [])]
      (each [mark name image] card-mark-emojis
        (def emoji
          (or (find |(= name ($ "name")) held)
              (let [path (util/path-join card-mark-dir image)
                    made (if (os/stat path)
                           (execute-plan executor (create-application-emoji-plan application-id name path))
                           {:error (string path " is missing")})]
                (if (made :ok)
                  (made :body)
                  (eprint "discord: could not upload the " name " emoji (" (made :error) "); its mark stays text")))))
        (when (dictionary? emoji) (put card-marks mark (emoji-spelling emoji))))))
  card-marks)
