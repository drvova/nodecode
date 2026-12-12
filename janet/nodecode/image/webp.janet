# webp.janet -- WebP read here: lossy, lossless, alpha, an animation's first frame.
#
# SPDX-License-Identifier: MIT AND BSD-3-Clause
#
# Upstream's engine/image/webp.lisp, in Janet.  `decode` reads all three of
# the format's forms:
#
#   VP8   lossy: one VP8 keyframe (RFC 6386) -- the boolean entropy decoder,
#         intra prediction, the inverse DCT and WHT, the loop filter -- then
#         YUV 4:2:0 to RGB;
#   VP8L  lossless (RFC 9649): prefix codes, LZ77 backward references, the
#         color cache and the four transforms;
#   VP8X  the extended container: the ALPH chunk's alpha under a lossy
#         picture, and of an animation (ANIM, ANMF) its first frame.
#
# Ported, through upstream's Lisp, from Go's golang.org/x/image v0.47.0,
# packages vp8, vp8l and webp (https://pkg.go.dev/golang.org/x/image),
# Copyright 2009 The Go Authors, under the BSD-3-Clause license at the end
# of this file.  Where Go and libwebp part, this follows libwebp, the decoder
# browsers and PIL run, so a picture decodes to the pixels everyone else
# sees: its YUV-to-RGB arithmetic and "fancy" chroma upsampling, its refusal
# of a prefix code that is not complete, its canonical codes for the simple
# code form, its predictors 14 and 15, and an animation's first frame on a
# transparent canvas.

(import ./media)

(defn- fail [& parts] (error (string ;parts)))

(defn- check-size [width height max-pixels]
  (when (and max-pixels (> (* width height) max-pixels))
    (fail "a WebP of " width "x" height ", past the " max-pixels " pixels one is decoded at")))

(defn- le [d at &opt bytes] (media/le d at (or bytes 3)))

# --------------------------------------------------------------------- tables

(def- vp8-zigzag
  "The raster position of each coefficient of a 4x4 block, in coding order."
  [0 1 4 8 5 2 3 6 9 12 13 10 7 11 14 15])

(def- vp8-bands
  "The probability band of each coefficient position, a sentinel last."
  [0 1 2 3 6 4 5 6 6 6 6 6 6 6 6 7
  0])

(def- vp8l-code-length-order
  "The order the code length code's own lengths are stored in."
  [17 18 0 1 2 3 4 5 16 6 7 8 9 10 11 12
  13 14 15])

(def- vp8-dc-quant
  "The DC dequantization factor of each quantizer index."
  [4 5 6 7 8 9 10 10 11 12 13 14 15 16 17 17
  18 19 20 20 21 21 22 22 23 23 24 25 25 26 27 28
  29 30 31 32 33 34 35 36 37 37 38 39 40 41 42 43
  44 45 46 46 47 48 49 50 51 52 53 54 55 56 57 58
  59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74
  75 76 76 77 78 79 80 81 82 83 84 85 86 87 88 89
  91 93 95 96 98 100 101 102 104 106 108 110 112 114 116 118
  122 124 126 128 130 132 134 136 138 140 143 145 148 151 154 157])

(def- vp8-ac-quant
  "The AC dequantization factor of each quantizer index."
  [4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19
  20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35
  36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51
  52 53 54 55 56 57 58 60 62 64 66 68 70 72 74 76
  78 80 82 84 86 88 90 92 94 96 98 100 102 104 106 108
  110 112 114 116 119 122 125 128 131 134 137 140 143 146 149 152
  155 158 161 164 167 170 173 177 181 185 189 193 197 201 205 209
  213 217 221 225 229 234 239 245 249 254 259 264 269 274 279 284])

(def- vp8-cat3456
  "The extra-bit probabilities of DCT_CAT3..6, twelve a category, zero-ended."
  [173 148 140 0 0 0 0 0 0 0 0 0 176 155 140 135
  0 0 0 0 0 0 0 0 180 157 141 134 130 0 0 0
  0 0 0 0 254 254 243 230 196 177 153 140 133 130 129 0])

(def- vp8-coefficient-update-probabilities
  "The probability that a frame updates each coefficient probability, [plane][band][context][token]."
  [255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 176 246 255 255 255 255 255 255 255 255 255 223 241 252 255
  255 255 255 255 255 255 255 249 253 253 255 255 255 255 255 255
  255 255 255 244 252 255 255 255 255 255 255 255 255 234 254 254
  255 255 255 255 255 255 255 255 253 255 255 255 255 255 255 255
  255 255 255 255 246 254 255 255 255 255 255 255 255 255 239 253
  254 255 255 255 255 255 255 255 255 254 255 254 255 255 255 255
  255 255 255 255 255 248 254 255 255 255 255 255 255 255 255 251
  255 254 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 253 254 255 255 255 255 255 255 255 255
  251 254 254 255 255 255 255 255 255 255 255 254 255 254 255 255
  255 255 255 255 255 255 255 254 253 255 254 255 255 255 255 255
  255 250 255 254 255 254 255 255 255 255 255 255 254 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 217 255 255 255 255 255 255 255
  255 255 255 225 252 241 253 255 255 254 255 255 255 255 234 250
  241 250 253 255 253 254 255 255 255 255 254 255 255 255 255 255
  255 255 255 255 223 254 254 255 255 255 255 255 255 255 255 238
  253 254 254 255 255 255 255 255 255 255 255 248 254 255 255 255
  255 255 255 255 255 249 254 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 253 255 255 255
  255 255 255 255 255 255 247 254 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 253 254 255
  255 255 255 255 255 255 255 252 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 254 254
  255 255 255 255 255 255 255 255 253 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 254
  253 255 255 255 255 255 255 255 255 250 255 255 255 255 255 255
  255 255 255 255 254 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  186 251 250 255 255 255 255 255 255 255 255 234 251 244 254 255
  255 255 255 255 255 255 251 251 243 253 254 255 254 255 255 255
  255 255 253 254 255 255 255 255 255 255 255 255 236 253 254 255
  255 255 255 255 255 255 255 251 253 253 254 254 255 255 255 255
  255 255 255 254 254 255 255 255 255 255 255 255 255 254 254 254
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 254 255 255 255 255 255 255 255 255 255 254 254
  255 255 255 255 255 255 255 255 255 254 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 254
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 248 255 255 255 255 255 255 255
  255 255 255 250 254 252 254 255 255 255 255 255 255 255 248 254
  249 253 255 255 255 255 255 255 255 255 253 253 255 255 255 255
  255 255 255 255 246 253 253 255 255 255 255 255 255 255 255 252
  254 251 254 254 255 255 255 255 255 255 255 254 252 255 255 255
  255 255 255 255 255 248 254 253 255 255 255 255 255 255 255 255
  253 255 254 254 255 255 255 255 255 255 255 255 251 254 255 255
  255 255 255 255 255 255 245 251 254 255 255 255 255 255 255 255
  255 253 253 254 255 255 255 255 255 255 255 255 255 251 253 255
  255 255 255 255 255 255 255 252 253 254 255 255 255 255 255 255
  255 255 255 254 255 255 255 255 255 255 255 255 255 255 252 255
  255 255 255 255 255 255 255 255 249 255 254 255 255 255 255 255
  255 255 255 255 255 254 255 255 255 255 255 255 255 255 255 255
  253 255 255 255 255 255 255 255 255 250 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 254 255 255 255 255 255
  255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255])

(def- vp8-default-coefficient-probabilities
  "The coefficient probabilities a keyframe starts from, [plane][band][context][token]."
  [128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128
  128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128
  128 253 136 254 255 228 219 128 128 128 128 128 189 129 242 255
  227 213 255 219 128 128 128 106 126 227 252 214 209 255 255 128
  128 128 1 98 248 255 236 226 255 255 128 128 128 181 133 238
  254 221 234 255 154 128 128 128 78 134 202 247 198 180 255 219
  128 128 128 1 185 249 255 243 255 128 128 128 128 128 184 150
  247 255 236 224 128 128 128 128 128 77 110 216 255 236 230 128
  128 128 128 128 1 101 251 255 241 255 128 128 128 128 128 170
  139 241 252 236 209 255 255 128 128 128 37 116 196 243 228 255
  255 255 128 128 128 1 204 254 255 245 255 128 128 128 128 128
  207 160 250 255 238 128 128 128 128 128 128 102 103 231 255 211
  171 128 128 128 128 128 1 152 252 255 240 255 128 128 128 128
  128 177 135 243 255 234 225 128 128 128 128 128 80 129 211 255
  194 224 128 128 128 128 128 1 1 255 128 128 128 128 128 128
  128 128 246 1 255 128 128 128 128 128 128 128 128 255 128 128
  128 128 128 128 128 128 128 128 198 35 237 223 193 187 162 160
  145 155 62 131 45 198 221 172 176 220 157 252 221 1 68 47
  146 208 149 167 221 162 255 223 128 1 149 241 255 221 224 255
  255 128 128 128 184 141 234 253 222 220 255 199 128 128 128 81
  99 181 242 176 190 249 202 255 255 128 1 129 232 253 214 197
  242 196 255 255 128 99 121 210 250 201 198 255 202 128 128 128
  23 91 163 242 170 187 247 210 255 255 128 1 200 246 255 234
  255 128 128 128 128 128 109 178 241 255 231 245 255 255 128 128
  128 44 130 201 253 205 192 255 255 128 128 128 1 132 239 251
  219 209 255 165 128 128 128 94 136 225 251 218 190 255 255 128
  128 128 22 100 174 245 186 161 255 199 128 128 128 1 182 249
  255 232 235 128 128 128 128 128 124 143 241 255 227 234 128 128
  128 128 128 35 77 181 251 193 211 255 205 128 128 128 1 157
  247 255 236 231 255 255 128 128 128 121 141 235 255 225 227 255
  255 128 128 128 45 99 188 251 195 217 255 224 128 128 128 1
  1 251 255 213 255 128 128 128 128 128 203 1 248 255 255 128
  128 128 128 128 128 137 1 177 255 224 255 128 128 128 128 128
  253 9 248 251 207 208 255 192 128 128 128 175 13 224 243 193
  185 249 198 255 255 128 73 17 171 221 161 179 236 167 255 234
  128 1 95 247 253 212 183 255 255 128 128 128 239 90 244 250
  211 209 255 255 128 128 128 155 77 195 248 188 195 255 255 128
  128 128 1 24 239 251 218 219 255 205 128 128 128 201 51 219
  255 196 186 128 128 128 128 128 69 46 190 239 201 218 255 228
  128 128 128 1 191 251 255 255 128 128 128 128 128 128 223 165
  249 255 213 255 128 128 128 128 128 141 124 248 255 255 128 128
  128 128 128 128 1 16 248 255 255 128 128 128 128 128 128 190
  36 230 255 236 255 128 128 128 128 128 149 1 255 128 128 128
  128 128 128 128 128 1 226 255 128 128 128 128 128 128 128 128
  247 192 255 128 128 128 128 128 128 128 128 240 128 255 128 128
  128 128 128 128 128 128 1 134 252 255 255 128 128 128 128 128
  128 213 62 250 255 255 128 128 128 128 128 128 55 93 255 128
  128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128
  128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128
  128 128 128 128 128 128 128 128 202 24 213 235 186 191 220 160
  240 175 255 126 38 182 232 169 184 228 174 255 187 128 61 46
  138 219 151 178 240 170 255 216 128 1 112 230 250 199 191 247
  159 255 255 128 166 109 228 252 211 215 255 174 128 128 128 39
  77 162 232 172 180 245 178 255 255 128 1 52 220 246 198 199
  249 220 255 255 128 124 74 191 243 183 193 250 221 255 255 128
  24 71 130 219 154 170 243 182 255 255 128 1 182 225 249 219
  240 255 224 128 128 128 149 150 226 252 216 205 255 171 128 128
  128 28 108 170 242 183 194 254 223 255 255 128 1 81 230 252
  204 203 255 192 128 128 128 123 102 209 247 188 196 255 233 128
  128 128 20 95 153 243 164 173 255 203 128 128 128 1 222 248
  255 216 213 128 128 128 128 128 168 175 246 252 235 205 255 255
  128 128 128 47 116 215 255 211 212 255 255 128 128 128 1 121
  236 253 212 214 255 255 128 128 128 141 84 213 252 201 202 255
  219 128 128 128 42 80 160 240 162 185 255 205 128 128 128 1
  1 255 128 128 128 128 128 128 128 128 244 1 255 128 128 128
  128 128 128 128 128 238 1 255 128 128 128 128 128 128 128 128])

(def- vp8-bmode-probabilities
  "The probabilities of a 4x4 subblock's intra mode, [above mode][left mode][tree node]."
  [231 120 48 89 115 113 120 152 112 152 179 64 126 170 118 46
  70 95 175 69 143 80 85 82 72 155 103 56 58 10 171 218
  189 17 13 152 114 26 17 163 44 195 21 10 173 121 24 80
  195 26 62 44 64 85 144 71 10 38 171 213 144 34 26 170
  46 55 19 136 160 33 206 71 63 20 8 114 114 208 12 9
  226 81 40 11 96 182 84 29 16 36 134 183 89 137 98 101
  106 165 148 72 187 100 130 157 111 32 75 80 66 102 167 99
  74 62 40 234 128 41 53 9 178 241 141 26 8 107 74 43
  26 146 73 166 49 23 157 65 38 105 160 51 52 31 115 128
  104 79 12 27 217 255 87 17 7 87 68 71 44 114 51 15
  186 23 47 41 14 110 182 183 21 17 194 66 45 25 102 197
  189 23 18 22 88 88 147 150 42 46 45 196 205 43 97 183
  117 85 38 35 179 61 39 53 200 87 26 21 43 232 171 56
  34 51 104 114 102 29 93 77 39 28 85 171 58 165 90 98
  64 34 22 116 206 23 34 43 166 73 107 54 32 26 51 1
  81 43 31 68 25 106 22 64 171 36 225 114 34 19 21 102
  132 188 16 76 124 62 18 78 95 85 57 50 48 51 193 101
  35 159 215 111 89 46 111 60 148 31 172 219 228 21 18 111
  112 113 77 85 179 255 38 120 114 40 42 1 196 245 209 10
  25 109 88 43 29 140 166 213 37 43 154 61 63 30 155 67
  45 68 1 209 100 80 8 43 154 1 51 26 71 142 78 78
  16 255 128 34 197 171 41 40 5 102 211 183 4 1 221 51
  50 17 168 209 192 23 25 82 138 31 36 171 27 166 38 44
  229 67 87 58 169 82 115 26 59 179 63 59 90 180 59 166
  93 73 154 40 40 21 116 143 209 34 39 175 47 15 16 183
  34 223 49 45 183 46 17 33 183 6 98 15 32 183 57 46
  22 24 128 1 54 17 37 65 32 73 115 28 128 23 128 205
  40 3 9 115 51 192 18 6 223 87 37 9 115 59 77 64
  21 47 104 55 44 218 9 54 53 130 226 64 90 70 205 40
  41 23 26 57 54 57 112 184 5 41 38 166 213 30 34 26
  133 152 116 10 32 134 39 19 53 221 26 114 32 73 255 31
  9 65 234 2 15 1 118 73 75 32 12 51 192 255 160 43
  51 88 31 35 67 102 85 55 186 85 56 21 23 111 59 205
  45 37 192 55 38 70 124 73 102 1 34 98 125 98 42 88
  104 85 117 175 82 95 84 53 89 128 100 113 101 45 75 79
  123 47 51 128 81 171 1 57 17 5 71 102 57 53 41 49
  38 33 13 121 57 73 26 1 85 41 10 67 138 77 110 90
  47 114 115 21 2 10 102 255 166 23 6 101 29 16 10 85
  128 101 196 26 57 18 10 102 102 213 34 20 43 117 20 15
  36 163 128 68 1 26 102 61 71 37 34 53 31 243 192 69
  60 71 38 73 119 28 222 37 68 45 128 34 1 47 11 245
  171 62 17 19 70 146 85 55 62 70 37 43 37 154 100 163
  85 160 1 63 9 92 136 28 64 32 201 85 75 15 9 9
  64 255 184 119 16 86 6 28 5 64 255 25 248 1 56 8
  17 132 137 255 55 116 128 58 15 20 82 135 57 26 121 40
  164 50 31 137 154 133 25 35 218 51 103 44 131 131 123 31
  6 158 86 40 64 135 148 224 45 183 128 22 26 17 131 240
  154 14 1 209 45 16 21 91 64 222 7 1 197 56 21 39
  155 60 138 23 102 213 83 12 13 54 192 255 68 47 28 85
  26 85 85 128 128 32 146 171 18 11 7 63 144 171 4 4
  246 35 27 10 146 174 171 12 26 128 190 80 35 99 180 80
  126 54 45 85 126 47 87 176 51 41 20 32 101 75 128 139
  118 146 116 128 85 56 41 15 176 236 85 37 9 62 71 30
  17 119 118 255 17 18 138 101 38 60 138 55 70 43 26 142
  146 36 19 30 171 255 97 27 20 138 45 61 62 219 1 81
  188 64 32 41 20 117 151 142 20 21 163 112 19 12 61 195
  128 48 4 24])

(def- vp8l-distance-map
  "The 120 short distance codes, each a (dy << 4) | (8 - dx) pair."
  [24 7 23 25 40 6 39 41 22 26 38 42 56 5 55 57
  21 27 54 58 37 43 72 4 71 73 20 28 53 59 70 74
  36 44 88 69 75 52 60 3 87 89 19 29 86 90 35 45
  68 76 85 91 51 61 104 2 103 105 18 30 102 106 34 46
  84 92 67 77 101 107 50 62 120 1 119 121 83 93 17 31
  100 108 66 78 118 122 33 47 117 123 49 63 99 109 82 94
  0 116 124 65 79 16 32 98 110 48 115 125 81 95 64 114
  126 97 111 80 113 127 96 112])

(def- reversed-bytes
  "Each byte with its bits in the opposite order."
  (seq [byte :range [0 256]]
    (var r 0)
    (for bit 0 8 (when (pos? (band byte (blshift 1 bit))) (+= r (blshift 1 (- 7 bit)))))
    r))

# How far a range of R+1 (below 127) shifts to come back over 127.
(def- norm-shift
  (seq [r :range [0 128]]
    (var len 0) (var v (+ r 1))
    (while (pos? v) (++ len) (set v (brshift v 1)))
    (- 8 len)))

# --------------------------------------------------------------- VP8: bools
# A partition is read one bool at a time, each at a probability out of 256
# that it is 0. VALUE holds the next 16 bits of the arithmetic code, RANGE
# the width of the current interval less one.

(defn- bool-reader
  "A reader of the partition of BUF from START below END: a function of a
  probability answering the next bool, or of :eof answering whether it ran
  past its end."
  [buf start end]
  (var pos start) (var rng 254) (var value 0) (var count 0) (var eof false)
  (fn [prob]
    (if (= prob :eof) eof
      (do
        (var ok true)
        (when (< count 8)
          (if (>= pos end)
            (do (set eof true) (set ok false))
            (do (set value (bor value (blshift (get buf pos) (- 8 count))))
              (++ pos) (+= count 8))))
        (if (not ok) false
          (let [split (+ 1 (brshift (* rng prob) 8))
                bit (>= value (blshift split 8))]
            (if bit
              (do (set rng (- rng split)) (set value (- value (blshift split 8))))
              (set rng (- split 1)))
            (when (< rng 127)
              (def shift (norm-shift rng))
              (set rng (- (blshift (+ rng 1) shift) 1))
              (set value (blshift value shift))
              (-= count shift))
            bit))))))

(defn- literal
  "The COUNT-bit unsigned number R decodes next, high bit first."
  [r count &opt prob]
  (def p (or prob 128))
  (var v 0)
  (for _ 0 count (set v (+ (* 2 v) (if (r p) 1 0))))
  v)

(defn- optional-signed [r count]
  (if (r 128)
    (let [m (literal r count)] (if (r 128) (- m) m))
    0))

(defmacro- ybr-at
  "The byte of the work area YBR at ROW, COL."
  [row col] ~(get ybr (+ (* 32 ,row) ,col)))

(defmacro- clip8 [v] ~(let [x ,v] (if (< x 0) 0 (if (> x 255) 255 x))))
(defn- wrap16 [v] (- (band (+ v 32768) 65535) 32768))

# --------------------------------------------------------------- VP8: a keyframe

(defn- vp8-decode
  "Decode the VP8 keyframe in DATA from START below END. => [Y U V width
  height y-stride uv-stride]: the luma plane at full size and the two chroma
  planes at half, each padded to whole 16x16 macroblocks and through the
  loop filter."
  [data start end max-pixels]
  (when (< (- end start) 10) (fail "a VP8 frame shorter than its 10-byte header"))
  (def tag (le data start))
  (when (odd? tag) (fail "a VP8 frame that is no keyframe"))
  (unless (and (= 0x9d (get data (+ start 3))) (= 0x01 (get data (+ start 4))) (= 0x2a (get data (+ start 5))))
    (fail "a VP8 keyframe without its start code"))
  (def width (band (le data (+ start 6) 2) 0x3fff))
  (def height (band (le data (+ start 8) 2) 0x3fff))
  (def first-start (+ start 10))
  (def first-end (+ first-start (brshift tag 5)))
  (when (or (zero? width) (zero? height)) (fail "a VP8 frame of no pixels"))
  (when (> first-end end) (fail "a VP8 first partition that runs past its frame"))
  (check-size width height max-pixels)
  (def mbw (brshift (+ width 15) 4))
  (def mbh (brshift (+ height 15) 4))
  (def y-stride (* 16 mbw))
  (def uv-stride (* 8 mbw))
  (def yp (buffer/new-filled (* y-stride 16 mbh) 0))
  (def up (buffer/new-filled (* uv-stride 8 mbh) 0))
  (def vp (buffer/new-filled (* uv-stride 8 mbh) 0))
  (def fp (bool-reader data first-start first-end))
  (var use-segment false) (var update-map false) (var relative-delta false)
  (def segment-quantizer (array/new-filled 4 0))
  (def segment-filter (array/new-filled 4 0))
  (def segment-probability (array/new-filled 3 255))
  (var filter-simple false) (var filter-level 0) (var sharpness 0) (var use-lf-delta false)
  (var ref-delta 0) (var mode-delta 0)
  # Dequantization, six factors a segment: y1 dc ac, y2 dc ac, uv dc ac.
  (def quant (array/new-filled 24 0))
  (def probabilities (array ;vp8-default-coefficient-probabilities))
  (var use-skip false) (var skip-probability 0)
  (var partitions nil) (var partition-mask 0)
  # The work area: a 26 x 32 window holding the macroblock being built and
  # the edge pixels it predicts from (luma at rows 1-16, columns 8-23; blue
  # chroma at rows 18-25, columns 8-15; red at rows 18-25, columns 24-31).
  (def ybr (buffer/new-filled (* 26 32) 0))
  (def coeff (array/new-filled 400 0))
  (def scratch (array/new-filled 16 0))
  (def up-pred (buffer/new-filled (* 4 mbw) 0))
  (def up-nz (array/new-filled mbw 0))
  (def up-nz-y16 (array/new-filled mbw 0))
  (def left-pred (buffer/new-filled 4 0))
  (var left-nz 0) (var left-nz-y16 0)
  (def pred-y4 (buffer/new-filled 16 0))
  (var use-pred-y16 false) (var pred-y16 0) (var pred-c8 0)
  (var nz-dc-mask 0) (var nz-ac-mask 0)
  (var segment 0)
  (def filter-params (array/new-filled 24 0))
  (def mb-filter (buffer/new-filled (* 4 mbw mbh) 0))
  (defn set-at [row col v] (put ybr (+ (* 32 row) col) v))
  # --- prediction ---
  (defn fill-block [y x size value]
    (for j 0 size
      (def o (+ (* 32 (+ y j)) x))
      (for i 0 size (put ybr (+ o i) value))))
  (defn average-top [y x size]
    (var s 0) (def o (+ (* 32 (- y 1)) x))
    (for i 0 size (+= s (get ybr (+ o i)))) s)
  (defn average-left [y x size]
    (var s 0)
    (for j 0 size (+= s (get ybr (+ (* 32 (+ y j)) (- x 1))))) s)
  (defn predict-tm [y x size]
    (def corner (get ybr (+ (* 32 (- y 1)) (- x 1))))
    (for j 0 size
      (def l (get ybr (+ (* 32 (+ y j)) (- x 1))))
      (def o (+ (* 32 (+ y j)) x))
      (for i 0 size
        (put ybr (+ o i) (clip8 (- (+ l (get ybr (+ (* 32 (- y 1)) x i))) corner))))))
  (defn predict-large [mode y x size]
    # The 16x16 luma and 8x8 chroma predictors; modes past HU are DC with
    # an edge missing: 10 the top, 11 the left, 12 both.
    (def shift (if (= size 16) 5 4))
    (case mode
      0 (fill-block y x size (brshift (+ (average-top y x size) (average-left y x size) size) shift))
      1 (predict-tm y x size)
      2 (for j 0 size
          (def o (+ (* 32 (+ y j)) x))
          (for i 0 size (put ybr (+ o i) (get ybr (+ (* 32 (- y 1)) x i)))))
      3 (for j 0 size
          (def l (get ybr (+ (* 32 (+ y j)) (- x 1))))
          (def o (+ (* 32 (+ y j)) x))
          (for i 0 size (put ybr (+ o i) l)))
      10 (fill-block y x size (brshift (+ (average-left y x size) (brshift size 1)) (- shift 1)))
      11 (fill-block y x size (brshift (+ (average-top y x size) (brshift size 1)) (- shift 1)))
      (fill-block y x size 0x80)))
  (defn rows [y x vals]
    (for k 0 16 (put ybr (+ (* 32 (+ y (brshift k 2))) x (band k 3)) (vals k))))
  (defn avg3 [u v w] (brshift (+ u (* 2 v) w 2) 2))
  (defn avg2 [u v] (brshift (+ u v 1) 1))
  (defn predict4 [mode y x]
    (case mode
      0 (fill-block y x 4 (brshift (+ (average-top y x 4) (average-left y x 4) 4) 3))
      1 (predict-tm y x 4)
      (let [t (+ (* 32 (- y 1)) x)
            a (get ybr (- t 1)) b (get ybr t) c (get ybr (+ t 1)) d (get ybr (+ t 2))
            e (get ybr (+ t 3)) f (get ybr (+ t 4)) g (get ybr (+ t 5)) h (get ybr (+ t 6)) h2 (get ybr (+ t 7))
            p (ybr-at y (- x 1)) q (ybr-at (+ y 1) (- x 1)) r (ybr-at (+ y 2) (- x 1)) s (ybr-at (+ y 3) (- x 1))]
        (case mode
          2 (let [abc (avg3 a b c) bcd (avg3 b c d) cde (avg3 c d e) df (avg3 d e f)]
              (rows y x [abc bcd cde df abc bcd cde df abc bcd cde df abc bcd cde df]))
          3 (let [ssr (avg3 s s r) srq (avg3 s r q) rqp (avg3 r q p) apq (avg3 a p q)]
              (rows y x [apq apq apq apq rqp rqp rqp rqp srq srq srq srq ssr ssr ssr ssr]))
          4 (let [srq (avg3 s r q) rqp (avg3 r q p) qpa (avg3 q p a) pab (avg3 p a b)
                  abc (avg3 a b c) bcd (avg3 b c d) cde (avg3 c d e)]
              (rows y x [pab abc bcd cde qpa pab abc bcd rqp qpa pab abc srq rqp qpa pab]))
          5 (let [ab (avg2 a b) bc (avg2 b c) cd (avg2 c d) de (avg2 d e)
                  rqp (avg3 r q p) qpa (avg3 q p a) pab (avg3 p a b)
                  abc (avg3 a b c) bcd (avg3 b c d) cde (avg3 c d e)]
              (rows y x [ab bc cd de pab abc bcd cde qpa ab bc cd rqp pab abc bcd]))
          6 (let [abc (avg3 b c d) bcd (avg3 c d e) cde (avg3 d e f) df (avg3 e f g)
                  efg (avg3 f g h) fgh (avg3 g h h2) ghh (avg3 h h2 h2)]
              (rows y x [abc bcd cde df bcd cde df efg cde df efg fgh df efg fgh ghh]))
          7 (let [ab (avg2 b c) bc (avg2 c d) cd (avg2 d e) de (avg2 e f)
                  abc (avg3 b c d) bcd (avg3 c d e) cde (avg3 d e f) df (avg3 e f g)
                  efg (avg3 f g h) fgh (avg3 g h h2)]
              (rows y x [ab bc cd de abc bcd cde df bc cd de efg bcd cde df fgh]))
          8 (let [sr (avg2 s r) rq (avg2 r q) qp (avg2 q p) pa (avg2 p a)
                  srq (avg3 s r q) rqp (avg3 r q p) qpa (avg3 q p a) pab (avg3 p a b)
                  abc (avg3 a b c) bcd (avg3 b c d)]
              (rows y x [pa pab abc bcd qp qpa pa pab rq rqp qp qpa sr srq rq rqp]))
          (let [pq (avg2 p q) qr (avg2 q r) rs (avg2 r s)
                pqr (avg3 p q r) qrs (avg3 q r s) rss (avg3 r s s)]
            (rows y x [pq pqr qr qrs qr qrs rs rss rs rss s s s s s s]))))))
  (defn top-left-mode [mbx mby mode]
    (cond (not= mode 0) mode
          (zero? mbx) (if (zero? mby) 12 11)
          (zero? mby) 10
          0))
  # --- the inverse transforms ---
  (defn mul1 [v] (+ v (brshift (* v 20091) 16)))
  (defn mul2 [v] (brshift (* v 35468) 16))
  (defn inverse-dct4 [y x base]
    (for i 0 4
      (def c0 (coeff (+ base i))) (def c4 (coeff (+ base 4 i)))
      (def c8 (coeff (+ base 8 i))) (def c12 (coeff (+ base 12 i)))
      (def a (+ c0 c8)) (def b (- c0 c8))
      (def c (- (mul2 c4) (mul1 c12))) (def d (+ (mul1 c4) (mul2 c12)))
      (def k (* 4 i))
      (put scratch k (+ a d)) (put scratch (+ k 1) (+ b c))
      (put scratch (+ k 2) (- b c)) (put scratch (+ k 3) (- a d)))
    (for j 0 4
      (def c0 (+ (scratch j) 4)) (def c4 (scratch (+ 4 j)))
      (def c8 (scratch (+ 8 j))) (def c12 (scratch (+ 12 j)))
      (def a (+ c0 c8)) (def b (- c0 c8))
      (def c (- (mul2 c4) (mul1 c12))) (def d (+ (mul1 c4) (mul2 c12)))
      (def o (+ (* 32 (+ y j)) x))
      (put ybr o (clip8 (+ (get ybr o) (brshift (+ a d) 3))))
      (put ybr (+ o 1) (clip8 (+ (get ybr (+ o 1)) (brshift (+ b c) 3))))
      (put ybr (+ o 2) (clip8 (+ (get ybr (+ o 2)) (brshift (- b c) 3))))
      (put ybr (+ o 3) (clip8 (+ (get ybr (+ o 3)) (brshift (- a d) 3))))))
  (defn inverse-dct4-dc [y x base]
    (def dc (brshift (+ (coeff base) 4) 3))
    (for j 0 4
      (def o (+ (* 32 (+ y j)) x))
      (for i 0 4 (put ybr (+ o i) (clip8 (+ (get ybr (+ o i)) dc))))))
  (defn inverse-dct8 [y x base dc-only]
    (var b base)
    (each [dy dx] [[0 0] [0 4] [4 0] [4 4]]
      (if dc-only (inverse-dct4-dc (+ y dy) (+ x dx) b) (inverse-dct4 (+ y dy) (+ x dx) b))
      (+= b 16)))
  (defn inverse-wht16 []
    (for i 0 4
      (def a0 (+ (coeff (+ 384 i)) (coeff (+ 396 i))))
      (def a1 (+ (coeff (+ 388 i)) (coeff (+ 392 i))))
      (def a2 (- (coeff (+ 388 i)) (coeff (+ 392 i))))
      (def a3 (- (coeff (+ 384 i)) (coeff (+ 396 i))))
      (put scratch i (+ a0 a1)) (put scratch (+ 8 i) (- a0 a1))
      (put scratch (+ 4 i) (+ a3 a2)) (put scratch (+ 12 i) (- a3 a2)))
    (for i 0 4
      (def k (* 4 i))
      (def dc (+ (scratch k) 3))
      (def a0 (+ dc (scratch (+ k 3))))
      (def a1 (+ (scratch (+ k 1)) (scratch (+ k 2))))
      (def a2 (- (scratch (+ k 1)) (scratch (+ k 2))))
      (def a3 (- dc (scratch (+ k 3))))
      (def out (* 64 i))
      (put coeff out (wrap16 (brshift (+ a0 a1) 3)))
      (put coeff (+ out 16) (wrap16 (brshift (+ a3 a2) 3)))
      (put coeff (+ out 32) (wrap16 (brshift (- a0 a1) 3)))
      (put coeff (+ out 48) (wrap16 (brshift (- a3 a2) 3)))))
  # --- the macroblock's modes and residuals ---
  (defn parse-pred-y16 [mbx]
    (def mode (if (not (fp 156)) (if (not (fp 163)) 0 2) (if (not (fp 128)) 3 1)))
    (for i 0 4 (put up-pred (+ (* 4 mbx) i) mode) (put left-pred i mode))
    (set pred-y16 mode))
  (defn parse-pred-y4 [mbx]
    (for j 0 4
      (var mode (get left-pred j))
      (for i 0 4
        (def p (* 9 (+ (* 10 (get up-pred (+ (* 4 mbx) i))) mode)))
        (defn b [k] (fp (vp8-bmode-probabilities (+ p k))))
        (set mode (cond (not (b 0)) 0
                        (not (b 1)) 1
                        (not (b 2)) 2
                        (not (b 3)) (cond (not (b 4)) 3 (not (b 5)) 4 5)
                        (not (b 6)) 6
                        (not (b 7)) 7
                        (not (b 8)) 8
                        9))
        (put pred-y4 (+ (* 4 j) i) mode)
        (put up-pred (+ (* 4 mbx) i) mode))
      (put left-pred j mode)))
  (defn parse-pred-c8 []
    (set pred-c8 (cond (not (fp 142)) 0 (not (fp 114)) 2 (not (fp 183)) 3 1)))
  (defn pindex [plane band context] (* 11 (+ (* 3 (+ (* 8 plane) band)) context)))
  (defn parse-block [r plane context dc-factor ac-factor skip-first base]
    # One 4x4 block's coefficients, dequantized into COEFF at BASE: 1 when
    # any token comes before its end of block, else 0.
    (var n (if skip-first 1 0))
    (var p (pindex plane (vp8-bands n) context))
    (if (not (r (probabilities p))) 0
      (do
        (var result nil)
        (while (nil? result)
          (if (= n 16) (set result 1)
            (do
              (++ n)
              (if (not (r (probabilities (+ p 1))))
                (set p (pindex plane (vp8-bands n) 0))
                (do
                  (var v 0)
                  (if (not (r (probabilities (+ p 2))))
                    (do (set v 1) (set p (pindex plane (vp8-bands n) 1)))
                    (do
                      (set v
                           (cond
                             (not (r (probabilities (+ p 3))))
                             (if (not (r (probabilities (+ p 4)))) 2
                               (+ 3 (literal r 1 (probabilities (+ p 5)))))
                             (not (r (probabilities (+ p 6))))
                             (if (not (r (probabilities (+ p 7))))
                               (+ 5 (literal r 1 159))
                               (+ 7 (* 2 (literal r 1 165)) (literal r 1 145)))
                             (let [b1 (literal r 1 (probabilities (+ p 8)))
                                   b0 (literal r 1 (probabilities (+ p 9 b1)))
                                   category (+ (* 2 b1) b0)]
                               (var extra 0)
                               (var k (* 12 category))
                               (while (not= 0 (vp8-cat3456 k))
                                 (set extra (+ (* 2 extra) (literal r 1 (vp8-cat3456 k))))
                                 (++ k))
                               (+ extra 3 (blshift 8 category)))))
                      (set p (pindex plane (vp8-bands n) 2))))
                  (def z (vp8-zigzag (- n 1)))
                  (var c (* v (if (> z 0) ac-factor dc-factor)))
                  (when (r 128) (set c (- c)))
                  (put coeff (+ base z) (wrap16 c))
                  (when (or (= n 16) (not (r (probabilities p))))
                    (set result 1)))))))
        result)))
  (defn parse-residuals [mbx r]
    # Every coefficient of the macroblock: true when there were none.
    (def q (* 6 segment))
    (var plane 3) (var nz-dc 0) (var nz-ac 0) (var base 0) (var bit 0)
    (when use-pred-y16
      (def nz (parse-block r 1 (+ left-nz-y16 (up-nz-y16 mbx)) (quant (+ q 2)) (quant (+ q 3)) false 384))
      (set left-nz-y16 nz)
      (put up-nz-y16 mbx nz)
      (inverse-wht16)
      (set plane 0))
    (defn blocks [size at plane dc ac skip-first]
      (def mask (- (blshift 1 size) 1))
      (var left (band (brshift left-nz at) mask))
      (var upv (band (brshift (up-nz mbx) at) mask))
      (for y 0 size
        (var nz (band (brshift left y) 1))
        (for x 0 size
          (set nz (parse-block r plane (+ nz (band (brshift upv x) 1)) dc ac skip-first base))
          (set upv (bor (band upv (bnot (blshift 1 x))) (blshift nz x)))
          (when (= nz 1) (set nz-ac (bor nz-ac (blshift 1 bit))))
          (when (not= 0 (coeff base)) (set nz-dc (bor nz-dc (blshift 1 bit))))
          (+= base 16) (++ bit))
        (set left (bor (band left (bnot (blshift 1 y))) (blshift nz y))))
      (set left-nz (bor (band left-nz (bnot (blshift mask at))) (blshift left at)))
      (put up-nz mbx (bor (band (up-nz mbx) (bnot (blshift mask at))) (blshift upv at))))
    (blocks 4 0 plane (quant q) (quant (+ q 1)) use-pred-y16)
    (blocks 2 4 2 (quant (+ q 4)) (quant (+ q 5)) false)
    (blocks 2 6 2 (quant (+ q 4)) (quant (+ q 5)) false)
    (set nz-dc-mask nz-dc)
    (set nz-ac-mask nz-ac)
    (and (zero? nz-dc) (zero? nz-ac)))
  # --- building the macroblock ---
  (defn prepare [mbx mby]
    (if (zero? mbx)
      (do (for y 0 17 (set-at y 7 0x81))
        (for y 17 26 (set-at y 7 0x81) (set-at y 23 0x81)))
      (do (for y 0 17 (set-at y 7 (ybr-at y 23)))
        (for y 17 26 (set-at y 7 (ybr-at y 15)) (set-at y 23 (ybr-at y 31)))))
    (if (zero? mby)
      (do (for x 7 28 (set-at 0 x 0x7f))
        (for x 7 16 (set-at 17 x 0x7f))
        (for x 23 32 (set-at 17 x 0x7f)))
      (let [y-row (+ (* (- (* 16 mby) 1) y-stride) (* 16 mbx))
            c-row (+ (* (- (* 8 mby) 1) uv-stride) (* 8 mbx))]
        (for i 0 16 (set-at 0 (+ 8 i) (get yp (+ y-row i))))
        (for i 0 8
          (set-at 17 (+ 8 i) (get up (+ c-row i)))
          (set-at 17 (+ 24 i) (get vp (+ c-row i))))
        (for i 16 20
          (set-at 0 (+ 8 i) (get yp (+ y-row (if (= mbx (- mbw 1)) 15 i)))))))
    (var y 4)
    (while (< y 16)
      (for x 24 28 (set-at y x (ybr-at 0 x)))
      (+= y 4)))
  (defn build [mbx mby]
    (when use-pred-y16 (predict-large (top-left-mode mbx mby pred-y16) 1 8 16))
    (for j 0 4
      (for i 0 4
        (def n (+ (* 4 j) i))
        (def y (+ (* 4 j) 1))
        (def x (+ (* 4 i) 8))
        (unless use-pred-y16 (predict4 (get pred-y4 n) y x))
        (cond (pos? (band nz-ac-mask (blshift 1 n))) (inverse-dct4 y x (* 16 n))
              (pos? (band nz-dc-mask (blshift 1 n))) (inverse-dct4-dc y x (* 16 n)))))
    (def mode (top-left-mode mbx mby pred-c8))
    (each [x base blocks] [[8 256 0x0f0000] [24 320 0xf00000]]
      (predict-large mode 18 x 8)
      (when (pos? (band (bor nz-ac-mask nz-dc-mask) blocks))
        (inverse-dct8 18 x base (zero? (band nz-ac-mask blocks)))))
    (for y 0 16
      (buffer/blit yp ybr (+ (* (+ (* 16 mby) y) y-stride) (* 16 mbx))
                   (+ (* 32 (+ 1 y)) 8) (+ (* 32 (+ 1 y)) 24)))
    (for y 0 8
      (def row (+ (* (+ (* 8 mby) y) uv-stride) (* 8 mbx)))
      (buffer/blit up ybr row (+ (* 32 (+ 18 y)) 8) (+ (* 32 (+ 18 y)) 16))
      (buffer/blit vp ybr row (+ (* 32 (+ 18 y)) 24) (+ (* 32 (+ 18 y)) 32))))
  # --- the loop filter ---
  (defn clamp15 [v] (max -16 (min 15 v)))
  (defn clamp127 [v] (max -128 (min 127 v)))
  (defn filter [pix n level ilevel hlevel index istep jstep inner]
    # N points from INDEX by ISTEP, each across the edge JSTEP before it: the
    # simple filter, else the normal filter's 4-tap INNER edge or 6-tap
    # macroblock edge.
    (var at index)
    (repeat n
      (def p3 (get pix (- at (* 4 jstep)))) (def p2 (get pix (- at (* 3 jstep))))
      (def p1 (get pix (- at (* 2 jstep)))) (def p0 (get pix (- at jstep)))
      (def q0 (get pix at)) (def q1 (get pix (+ at jstep)))
      (def q2 (get pix (+ at (* 2 jstep)))) (def q3 (get pix (+ at (* 3 jstep))))
      (defn adjust [a]
        # P0 and Q0 moved toward each other by A; => Q0's step.
        (def a1 (clamp15 (brshift (+ a 4) 3)))
        (def a2 (clamp15 (brshift (+ a 3) 3)))
        (put pix (- at jstep) (clip8 (+ p0 a2)))
        (put pix at (clip8 (- q0 a1)))
        a1)
      (unless (or (> (+ (* 2 (math/abs (- p0 q0))) (brshift (math/abs (- p1 q1)) 1)) level)
                  (and (not filter-simple)
                       (or (> (math/abs (- p3 p2)) ilevel) (> (math/abs (- p2 p1)) ilevel)
                           (> (math/abs (- p1 p0)) ilevel) (> (math/abs (- q1 q0)) ilevel)
                           (> (math/abs (- q2 q1)) ilevel) (> (math/abs (- q3 q2)) ilevel))))
        (cond
          (or filter-simple (> (math/abs (- p1 p0)) hlevel) (> (math/abs (- q1 q0)) hlevel))
          (adjust (+ (* 3 (- q0 p0)) (clamp127 (- p1 q1))))
          inner
          (let [a3 (brshift (+ (adjust (* 3 (- q0 p0))) 1) 1)]
            (put pix (- at (* 2 jstep)) (clip8 (+ p1 a3)))
            (put pix (+ at jstep) (clip8 (- q1 a3))))
          # The taps 1, 2 and 3 from the edge move by 27, 18 and 9 128ths of A.
          (let [a (clamp127 (+ (* 3 (- q0 p0)) (clamp127 (- p1 q1))))
                d1 (brshift (+ (* 27 a) 63) 7) d2 (brshift (+ (* 18 a) 63) 7) d3 (brshift (+ (* 9 a) 63) 7)]
            (put pix (- at (* 3 jstep)) (clip8 (+ p2 d3)))
            (put pix (- at (* 2 jstep)) (clip8 (+ p1 d2)))
            (put pix (- at jstep) (clip8 (+ p0 d1)))
            (put pix at (clip8 (- q0 d1)))
            (put pix (+ at jstep) (clip8 (- q1 d2)))
            (put pix (+ at (* 2 jstep)) (clip8 (- q2 d3))))))
      (+= at istep)))
  (defn loop-filter []
    (for mby 0 mbh
      (for mbx 0 mbw
        (def m (* 4 (+ (* mbw mby) mbx)))
        (def level (get mb-filter m))
        (def ilevel (get mb-filter (+ m 1)))
        (def hlevel (get mb-filter (+ m 2)))
        (def inner (= 1 (get mb-filter (+ m 3))))
        (def yi (* 16 (+ (* mby y-stride) mbx)))
        (def ci (* 8 (+ (* mby uv-stride) mbx)))
        (unless (zero? level)
          # The left edge and the inner columns, then the top edge and the
          # inner rows; chroma, under the normal filter only, has one inner
          # edge at 4.
          (each across-columns [true false]
            (def ys (if across-columns y-stride 1)) (def yj (if across-columns 1 y-stride))
            (def cs (if across-columns uv-stride 1)) (def cj (if across-columns 1 uv-stride))
            (defn edge [lvl k inr]
              (filter yp 16 lvl ilevel hlevel (+ yi (* k yj)) ys yj inr)
              (unless (or filter-simple (> k 4))
                (filter up 8 lvl ilevel hlevel (+ ci (* k cj)) cs cj inr)
                (filter vp 8 lvl ilevel hlevel (+ ci (* k cj)) cs cj inr)))
            (when (> (if across-columns mbx mby) 0) (edge (+ level 4) 0 false))
            (when inner (each k [4 8 12] (edge level k true))))))))
  # --- the frame header ---
  (fp 128)                   # color space
  (fp 128)                   # clamping type
  (set use-segment (fp 128))
  (when use-segment
    (set update-map (fp 128))
    (when (fp 128)
      (set relative-delta (not (fp 128)))
      (for i 0 4 (put segment-quantizer i (optional-signed fp 7)))
      (for i 0 4 (put segment-filter i (optional-signed fp 6))))
    (when update-map
      (for i 0 3 (put segment-probability i (if (fp 128) (literal fp 8) 255)))))
  (set filter-simple (fp 128))
  (set filter-level (literal fp 6))
  (set sharpness (literal fp 3))
  (set use-lf-delta (fp 128))
  (when (and use-lf-delta (fp 128))
    # Of the deltas, a keyframe's filter takes the first of each: the intra
    # frame's, and the 4x4 prediction mode's.
    (for i 0 4 (def v (optional-signed fp 6)) (when (zero? i) (set ref-delta v)))
    (for i 0 4 (def v (optional-signed fp 6)) (when (zero? i) (set mode-delta v))))
  (let [count (blshift 1 (literal fp 2))
        sizes first-end]
    (var at (+ sizes (* 3 (- count 1))))
    (when (> at end) (fail "VP8 partition sizes that run past the frame"))
    (set partitions (array/new-filled count nil))
    (set partition-mask (- count 1))
    (for i 0 (- count 1)
      (def size (le data (+ sizes (* 3 i))))
      (when (> (+ at size) end) (fail "a VP8 partition that runs past the frame"))
      (put partitions i (bool-reader data at (+ at size)))
      (+= at size))
    (put partitions (- count 1) (bool-reader data at end)))
  (let [base (literal fp 7)
        y1-dc (optional-signed fp 4)
        y2-dc (optional-signed fp 4)
        y2-ac (optional-signed fp 4)
        uv-dc (optional-signed fp 4)
        uv-ac (optional-signed fp 4)]
    (for s 0 4
      (def q (cond (not use-segment) base
                   relative-delta (+ base (segment-quantizer s))
                   (segment-quantizer s)))
      (def k (* 6 s))
      (defn dc [delta &opt top] (vp8-dc-quant (max 0 (min (or top 127) (+ q delta)))))
      (defn ac [delta] (vp8-ac-quant (max 0 (min 127 (+ q delta)))))
      (put quant k (dc y1-dc))
      (put quant (+ k 1) (ac 0))
      (put quant (+ k 2) (* 2 (dc y2-dc)))
      (put quant (+ k 3) (max 8 (div (* 155 (ac y2-ac)) 100)))
      (put quant (+ k 4) (dc uv-dc 117))
      (put quant (+ k 5) (ac uv-ac))))
  (fp 128)                   # refresh entropy probabilities: one frame keeps none
  (for i 0 1056
    (when (fp (vp8-coefficient-update-probabilities i))
      (put probabilities i (literal fp 8))))
  (set use-skip (fp 128))
  (when use-skip (set skip-probability (literal fp 8)))
  (when (fp :eof) (fail "a VP8 frame header cut short"))
  (unless (zero? filter-level)
    (for s 0 4
      (def base (if use-segment (+ (segment-filter s) (if relative-delta filter-level 0)) filter-level))
      (for j 0 2
        (var level base)
        (def k (* 3 (+ (* 2 s) j)))
        (when use-lf-delta
          (+= level ref-delta)
          (when (= j 1) (+= level mode-delta)))
        (set level (max 0 (min 63 level)))
        (when (> level 0)
          (var ilevel level)
          (when (> sharpness 0)
            (set ilevel (min (brshift ilevel (if (> sharpness 4) 2 1)) (- 9 sharpness))))
          (set ilevel (max ilevel 1))
          (put filter-params k (+ (* 2 level) ilevel))
          (put filter-params (+ k 1) ilevel)
          (put filter-params (+ k 2) (cond (>= level 40) 2 (>= level 15) 1 0))))))
  # --- the macroblocks ---
  (for mby 0 mbh
    (for i 0 4 (put left-pred i 0))
    (set left-nz 0) (set left-nz-y16 0)
    (def r (partitions (band mby partition-mask)))
    (for mbx 0 mbw
      (when update-map
        (set segment (if (not (fp (segment-probability 0)))
                       (literal fp 1 (segment-probability 1))
                       (+ 2 (literal fp 1 (segment-probability 2))))))
      (var skip (and use-skip (fp skip-probability)))
      (for i 0 400 (put coeff i 0))
      (prepare mbx mby)
      (set use-pred-y16 (fp 145))
      (if use-pred-y16 (parse-pred-y16 mbx) (parse-pred-y4 mbx))
      (parse-pred-c8)
      (if (not skip)
        (set skip (parse-residuals mbx r))
        (do
          (when use-pred-y16 (set left-nz-y16 0) (put up-nz-y16 mbx 0))
          (set left-nz 0) (put up-nz mbx 0) (set nz-dc-mask 0) (set nz-ac-mask 0)))
      (build mbx mby)
      (def k (* 3 (+ (* 2 segment) (if use-pred-y16 0 1))))
      (def m (* 4 (+ (* mbw mby) mbx)))
      (put mb-filter m (filter-params k))
      (put mb-filter (+ m 1) (filter-params (+ k 1)))
      (put mb-filter (+ m 2) (filter-params (+ k 2)))
      (put mb-filter (+ m 3) (if (or (not use-pred-y16) (not skip)) 1 0))))
  (when (fp :eof) (fail "a VP8 first partition cut short"))
  (each r partitions (when (r :eof) (fail "a VP8 token partition cut short")))
  (unless (zero? filter-level) (loop-filter))
  [yp up vp width height y-stride uv-stride])

# --------------------------------------------------------------- VP8: to RGB
# libwebp's "fancy upsampling" (src/dsp/upsampling.c): each chroma sample is
# spread over the 2x2 luma pixels it covers by weights 9-3-3-1 toward its
# neighbours, then BT.601 at limited range in 14-bit fixed point
# (src/dsp/yuv.h).

(defmacro- yuv-clip [v] ~(let [x ,v] (if (and (>= x 0) (<= x 16383)) (brshift x 6) (if (< x 0) 0 255))))

(defn- yuv-to-rgb
  "The picture in planes YP, UP and VP as WIDTH x HEIGHT pixels of CHANNELS
  samples, R G B and, with 4, an alpha of 255."
  [yp up vp width height y-stride uv-stride channels]
  (def out (buffer/new-filled (* width height channels) (if (= channels 4) 255 0)))
  (defn put-px [y u v at]
    (def luma (brshift (* y 19077) 8))
    (put out at (yuv-clip (+ luma (brshift (* v 26149) 8) -14234)))
    (put out (+ at 1) (yuv-clip (+ luma (- (brshift (* u 6419) 8)) (- (brshift (* v 13320) 8)) 8708)))
    (put out (+ at 2) (yuv-clip (+ luma (brshift (* u 33050) 8) -17685))))
  (defn pair [top-y bottom-y top-uv cur-uv top-out bottom-out]
    # Luma rows TOP-Y and BOTTOM-Y (nil for none) between chroma rows TOP-UV
    # and CUR-UV, written at TOP-OUT and BOTTOM-OUT.
    (var tl-u (get up top-uv)) (var tl-v (get vp top-uv))
    (var l-u (get up cur-uv)) (var l-v (get vp cur-uv))
    (defn edge [x]
      # Column X, at an edge: its one chroma column, weighted 3-1 between the rows.
      (put-px (get yp (+ top-y x)) (brshift (+ (* 3 tl-u) l-u 2) 2) (brshift (+ (* 3 tl-v) l-v 2) 2)
              (+ top-out (* channels x)))
      (when bottom-y
        (put-px (get yp (+ bottom-y x)) (brshift (+ (* 3 l-u) tl-u 2) 2) (brshift (+ (* 3 l-v) tl-v 2) 2)
                (+ bottom-out (* channels x)))))
    (edge 0)
    (for x 1 (+ 1 (brshift (- width 1) 1))
      (def t-u (get up (+ top-uv x))) (def t-v (get vp (+ top-uv x)))
      (def u (get up (+ cur-uv x))) (def v (get vp (+ cur-uv x)))
      (def avg-u (+ tl-u t-u l-u u 8)) (def avg-v (+ tl-v t-v l-v v 8))
      (def d12-u (brshift (+ avg-u (* 2 (+ t-u l-u))) 3))
      (def d12-v (brshift (+ avg-v (* 2 (+ t-v l-v))) 3))
      (def d03-u (brshift (+ avg-u (* 2 (+ tl-u u))) 3))
      (def d03-v (brshift (+ avg-v (* 2 (+ tl-v v))) 3))
      (def odd (- (* 2 x) 1))
      (def even (* 2 x))
      (put-px (get yp (+ top-y odd)) (brshift (+ d12-u tl-u) 1) (brshift (+ d12-v tl-v) 1)
              (+ top-out (* channels odd)))
      (put-px (get yp (+ top-y even)) (brshift (+ d03-u t-u) 1) (brshift (+ d03-v t-v) 1)
              (+ top-out (* channels even)))
      (when bottom-y
        (put-px (get yp (+ bottom-y odd)) (brshift (+ d03-u l-u) 1) (brshift (+ d03-v l-v) 1)
                (+ bottom-out (* channels odd)))
        (put-px (get yp (+ bottom-y even)) (brshift (+ d12-u u) 1) (brshift (+ d12-v v) 1)
                (+ bottom-out (* channels even))))
      (set tl-u t-u) (set tl-v t-v) (set l-u u) (set l-v v))
    (when (even? width) (edge (- width 1))))
  (def row-out (* width channels))
  (pair 0 nil 0 0 0 0)
  (for k 1 (+ 1 (brshift (- height 1) 1))
    (pair (* y-stride (- (* 2 k) 1)) (* y-stride (* 2 k))
          (* uv-stride (- k 1)) (* uv-stride k)
          (* row-out (- (* 2 k) 1)) (* row-out (* 2 k))))
  (when (even? height)
    (def k (- (brshift height 1) 1))
    (pair (* y-stride (- height 1)) nil (* uv-stride k) (* uv-stride k) (* row-out (- height 1)) 0))
  out)

# --------------------------------------------------------------- VP8L

(defn- tiles [size bits] (brshift (+ size (- (blshift 1 bits) 1)) bits))

(defn- mul32
  "(A * M) mod 2^32 for unsigned 32-bit A and M, exactly."
  [a m]
  (def al (% a 65536))
  (def ah (div a 65536))
  (% (+ (* al m) (* (% (* ah m) 65536) 65536)) 4294967296))

# --------------------------------------------------------------- VP8L: the transforms

(defn- unpredict
  "The predictor transform: each pixel was stored less a prediction from its
  neighbours, by the mode of its tile."
  [pix width height bits modes]
  (when (and (pos? width) (pos? height))
    (put pix 3 (band (+ (get pix 3) 255) 255))
    (for q 4 (* 4 width) (put pix q (band (+ (get pix q) (get pix (- q 4))) 255)))
    (var p (* 4 width))
    (def tiles-per-row (tiles width bits))
    (def mask (- (blshift 1 bits) 1))
    (var top 0)
    (for y 1 height
      (for k 0 4 (put pix (+ p k) (band (+ (get pix (+ p k)) (get pix (+ top k))) 255)))
      (+= p 4) (+= top 4)
      (var q (* 4 (brshift y bits) tiles-per-row))
      (var mode (band (get modes (+ q 1)) 0x0f))
      (+= q 4)
      (for x 1 width
        (when (zero? (band x mask))
          (set mode (band (get modes (+ q 1)) 0x0f))
          (+= q 4))
        (if (or (zero? mode) (> mode 13))
          (put pix (+ p 3) (band (+ (get pix (+ p 3)) 255) 255))
          (do
            (var chosen mode)
            (when (= mode 11)
              (var sum-l 0) (var sum-t 0)
              (for k 0 4
                (def tl (get pix (+ top k -4)))
                (+= sum-l (math/abs (- (get pix (+ top k)) tl)))
                (+= sum-t (math/abs (- (get pix (+ p k -4)) tl))))
              (set chosen (if (< sum-l sum-t) 1 2)))
            (for k 0 4
              (def l (get pix (+ p k -4)))
              (def tt (get pix (+ top k)))
              (def tr (get pix (+ top k 4)))
              (def tl (get pix (+ top k -4)))
              (def pred
                (case chosen
                  1 l 2 tt 3 tr 4 tl
                  5 (brshift (+ (brshift (+ l tr) 1) tt) 1)
                  6 (brshift (+ l tl) 1)
                  7 (brshift (+ l tt) 1)
                  8 (brshift (+ tl tt) 1)
                  9 (brshift (+ tt tr) 1)
                  10 (brshift (+ (brshift (+ l tl) 1) (brshift (+ tt tr) 1)) 1)
                  12 (max 0 (min 255 (- (+ l tt) tl)))
                  13 (let [a (brshift (+ l tt) 1) d (- a tl)
                           half (if (< d 0) (- (div (- d) 2)) (div d 2))]
                       (max 0 (min 255 (+ a half))))))
              (put pix (+ p k) (band (+ (get pix (+ p k)) pred) 255)))))
        (+= p 4) (+= top 4))))
  pix)

(defn- uncross-color [pix width height bits multipliers]
  (defn s8 [b] (if (> b 127) (- b 256) b))
  (var p 0)
  (def tiles-per-row (tiles width bits))
  (def mask (- (blshift 1 bits) 1))
  (for y 0 height
    (var q (* 4 (brshift y bits) tiles-per-row))
    (var g2r 0) (var g2b 0) (var r2b 0)
    (for x 0 width
      (when (zero? (band x mask))
        (set r2b (s8 (get multipliers q)))
        (set g2b (s8 (get multipliers (+ q 1))))
        (set g2r (s8 (get multipliers (+ q 2))))
        (+= q 4))
      (def green (s8 (get pix (+ p 1))))
      (def red (band (+ (get pix p) (brshift (* g2r green) 5)) 255))
      (def blue (band (+ (get pix (+ p 2)) (brshift (* g2b green) 5) (brshift (* r2b (s8 red)) 5)) 255))
      (put pix p red)
      (put pix (+ p 2) blue)
      (+= p 4)))
  pix)

(defn- add-green [pix]
  (var p 0)
  (def n (length pix))
  (while (< p n)
    (def g (get pix (+ p 1)))
    (put pix p (band (+ (get pix p) g) 255))
    (put pix (+ p 2) (band (+ (get pix (+ p 2)) g) 255))
    (+= p 4))
  pix)

(defn- unindex
  "The color indexing transform: each pixel's green is an index into
  PALETTE, 2^BITS of them packed into one when the palette is small."
  [pix width height bits palette]
  (if (zero? bits)
    (do (var p 0)
      (while (< p (length pix))
        (def i (* 4 (get pix (+ p 1))))
        (buffer/blit pix palette p i (+ i 4))
        (+= p 4))
      pix)
    (let [out (buffer/new-filled (* 4 width height) 0)
          per-pixel (brshift 8 bits)
          value-mask (- (blshift 1 per-pixel) 1)
          x-mask (- (blshift 1 bits) 1)]
      (var d 0) (var p 0) (var v 0)
      (for y 0 height
        (for x 0 width
          (when (zero? (band x x-mask))
            (set v (get pix (+ p 1)))
            (+= p 4))
          (def i (* 4 (band v value-mask)))
          (buffer/blit out palette d i (+ i 4))
          (+= d 4)
          (set v (brshift v per-pixel))))
      out)))

(defn- vp8l-decode
  "Decode the VP8L stream in DATA from START below END. With WIDTH and
  HEIGHT the stream is headerless, as an ALPH chunk's is. => [pixels width
  height alpha?], PIXELS 4 bytes R G B A a pixel."
  [data start end max-pixels &opt width height]
  # Bits, least significant first.
  (var pos start) (var bits 0) (var count 0)
  (defn pull []
    (when (< pos end)
      (set bits (bor bits (blshift (get data pos) count)))
      (++ pos) (+= count 8)
      true))
  (defn drop [k] (set bits (brshift bits k)) (-= count k))
  (defn read [k]
    (while (< count k) (unless (pull) (fail "a VP8L stream that ends early")))
    (def v (band bits (- (blshift 1 k) 1)))
    (drop k)
    v)
  # Prefix codes: a binary tree of CHILDREN (-1 at a leaf, whose symbol is
  # in SYMBOLS) with a 7-bit table in front: an entry is the symbol and its
  # length plus one for a code that short, else the tree node 7 bits reach.
  (defn insert [code symbol cbits clen]
    (def table (code :table))
    (def children (code :children))
    (var len clen)
    (var base 0)
    (if (> len 7)
      (set base (brshift (reversed-bytes (band (brshift cbits (- len 7)) 0xff)) 1))
      (do
        (set base (brshift (reversed-bytes (band cbits 0xff)) (- 8 len)))
        (for i 0 (blshift 1 (- 7 len))
          (put table (bor base (blshift i len)) (bor (blshift symbol 8) (+ len 1))))))
    (var n 0) (var jump 7)
    (while (> len 0)
      (-- len)
      (case (children n)
        -1 (fail "a VP8L prefix code with one code inside another")
        0 (let [used (code :used)]
            (when (> (+ used 2) (length children)) (fail "a VP8L prefix code with more codes than symbols"))
            (put children n used)
            (put code :used (+ used 2))))
      (set n (+ (children n) (band 1 (brshift cbits len))))
      (-- jump)
      (when (and (zero? jump) (zero? (table base)))
        (put table base (blshift n 8))))
    (case (children n)
      -1 nil
      0 (put children n -1)
      (fail "a VP8L prefix code with one code inside another"))
    (put (code :symbols) n symbol))
  (defn build-code [lengths]
    # The prefix code whose symbols have LENGTHS, as libwebp builds it: one
    # symbol alone takes no bits, and more must fill the code space exactly.
    (var cnt 0) (var last 0) (var kraft 0)
    (for s 0 (length lengths)
      (def l (lengths s))
      (unless (zero? l) (++ cnt) (set last s) (+= kraft (blshift 1 (- 15 l)))))
    (when (zero? cnt) (fail "a VP8L prefix code of no symbols"))
    (def size (- (* 2 cnt) 1))
    (def code @{:table (array/new-filled 128 0) :children (array/new-filled size 0)
                :symbols (array/new-filled size 0) :used 1})
    (if (= cnt 1)
      (insert code last 0 0)
      (do
        (unless (= kraft (blshift 1 15)) (fail "a VP8L prefix code that is not complete"))
        (def histogram (array/new-filled 16 0))
        (def next (array/new-filled 16 0))
        (each l lengths (unless (zero? l) (put histogram l (+ 1 (histogram l)))))
        (var c 0)
        (for l 1 16
          (set c (blshift (+ c (histogram (- l 1))) 1))
          (put next l c))
        (for s 0 (length lengths)
          (def l (lengths s))
          (unless (zero? l)
            (insert code s (next l) l)
            (put next l (+ 1 (next l)))))))
    code)
  (defn next-symbol [code]
    (var n 0)
    (var done nil)
    # The table, while 7 bits are at hand; then the tree, a bit at a time.
    (when (or (>= count 7) (pull))
      (def entry ((code :table) (band bits 127)))
      (def len (band entry 0xff))
      (if (not (zero? len))
        (do (drop (- len 1)) (set done (brshift entry 8)))
        (do (set n (brshift entry 8)) (drop 7))))
    (if done done
      (do
        (def children (code :children))
        (while (not= (children n) -1)
          (when (and (zero? count) (not (pull))) (fail "a VP8L stream that ends early"))
          (set n (+ (children n) (band bits 1)))
          (drop 1))
        ((code :symbols) n))))
  (defn read-code [alphabet-size]
    (def lengths (array/new-filled alphabet-size 0))
    (if (= 1 (read 1))
      (let [cnt (+ 1 (read 1))
            first (read (if (= 1 (read 1)) 8 1))]
        (when (>= first alphabet-size) (fail "a VP8L code for a symbol past its alphabet"))
        (put lengths first 1)
        (when (= cnt 2)
          (def second (read 8))
          (when (>= second alphabet-size) (fail "a VP8L code for a symbol past its alphabet"))
          (put lengths second 1)))
      (let [codes (+ 4 (read 4))
            length-lengths (array/new-filled 19 0)]
        (when (> codes 19) (fail "a VP8L code length code of " codes " lengths"))
        (for i 0 codes (put length-lengths (vp8l-code-length-order i) (read 3)))
        (def length-code (build-code length-lengths))
        (var limit alphabet-size)
        (when (= 1 (read 1))
          (set limit (+ 2 (read (+ 2 (* 2 (read 3))))))
          (when (> limit alphabet-size) (fail "a VP8L code with more lengths than symbols")))
        (var symbol 0) (var previous 8)
        (while (and (< symbol alphabet-size) (> limit 0))
          (-- limit)
          (def len (next-symbol length-code))
          (if (< len 16)
            (do (put lengths symbol len) (++ symbol) (unless (zero? len) (set previous len)))
            (let [k (- len 16)
                  rep (+ (read ([2 3 7] k)) ([3 3 11] k))
                  value (if (= len 16) previous 0)]
              (when (> (+ symbol rep) alphabet-size) (fail "a VP8L code with more lengths than symbols"))
              (repeat rep (put lengths symbol value) (++ symbol)))))))
    (build-code lengths))
  (defn prefixed [symbol]
    # A length or distance: SYMBOL, and extra bits read after it.
    (if (< symbol 4) (+ symbol 1)
      (let [extra (brshift (- symbol 2) 1)]
        (+ (blshift (+ 2 (band symbol 1)) extra) (read extra) 1))))
  (defn decode-pixels [width height top-level]
    # The WIDTH x HEIGHT image coded next, 4 bytes R G B A a pixel. Only the
    # top-level image may switch prefix codes by region.
    (var cache nil) (var cache-shift 0) (var cache-bits 0)
    (when (= 1 (read 1))
      (set cache-bits (read 4))
      (unless (<= 1 cache-bits 11) (fail "a VP8L color cache of " cache-bits " bits"))
      (set cache (array/new-filled (blshift 1 cache-bits) 0))
      (set cache-shift (- 32 cache-bits)))
    (var meta-bits 0) (var meta nil) (var group-count 1)
    (when (and top-level (= 1 (read 1)))
      (set meta-bits (+ 2 (read 3)))
      (set meta (decode-pixels (tiles width meta-bits) (tiles height meta-bits) false))
      (var most 0)
      (var p 0)
      (while (< p (length meta))
        (set most (max most (bor (blshift (get meta p) 8) (get meta (+ p 1)))))
        (+= p 4))
      # libwebp's encoder writes at most 2600 groups (MAX_HUFF_IMAGE_SIZE).
      (when (>= most 2600) (fail "a VP8L image of " (+ 1 most) " prefix code groups"))
      (set group-count (+ 1 most)))
    (def groups
      (seq [_ :range [0 group-count]]
        [(read-code (+ 280 (if cache (blshift 1 cache-bits) 0)))
         (read-code 256) (read-code 256) (read-code 256) (read-code 40)]))
    (def pix (buffer/new-filled (* 4 width height) 0))
    (def total (length pix))
    (def meta-mask (if (zero? meta-bits) 0 (- (blshift 1 meta-bits) 1)))
    (def tiles-per-row (if (zero? meta-bits) 0 (tiles width meta-bits)))
    (var p 0) (var cached 0) (var x 0) (var y 0)
    (var group (groups 0))
    (var lookup (not= meta-mask 0))
    (while (< p total)
      (when lookup
        (def i (* 4 (+ (* tiles-per-row (brshift y meta-bits)) (brshift x meta-bits))))
        (set group (groups (bor (blshift (get meta i) 8) (get meta (+ i 1))))))
      (def green (next-symbol (group 0)))
      (cond
        (< green 256)
        (do (put pix p (next-symbol (group 1)))
          (put pix (+ p 1) green)
          (put pix (+ p 2) (next-symbol (group 2)))
          (put pix (+ p 3) (next-symbol (group 3))))
        (< green 280)
        (let [len (prefixed (- green 256))
              dcode (prefixed (next-symbol (group 4)))
              distance (if (> dcode 120) (- dcode 120)
                         (let [d (vp8l-distance-map (- dcode 1))]
                           (max 1 (+ (* (brshift d 4) width) (- 8 (band d 0xf))))))
              stop (+ p (* 4 len))]
          (var q (- p (* 4 distance)))
          (when (or (< q 0) (> stop total)) (fail "a VP8L backward reference outside the picture"))
          (while (< p stop) (put pix p (get pix q)) (++ p) (++ q))
          (+= x len)
          (while (>= x width) (-= x width) (++ y))
          (set lookup (not= meta-mask 0)))
        (do
          (unless cache (fail "a VP8L color cache symbol with no cache"))
          (while (< cached p)
            (def argb (+ (* 16777216 (get pix (+ cached 3))) (* 65536 (get pix cached))
                         (* 256 (get pix (+ cached 1))) (get pix (+ cached 2))))
            (put cache (div (mul32 argb 0x1e35a7bd) (blshift 1 cache-shift)) argb)
            (+= cached 4))
          (def index (- green 280))
          (when (>= index (length cache)) (fail "a VP8L color cache index past the cache"))
          (def argb (cache index))
          (put pix p (% (div argb 65536) 256))
          (put pix (+ p 1) (% (div argb 256) 256))
          (put pix (+ p 2) (% argb 256))
          (put pix (+ p 3) (div argb 16777216))))
      # A literal or a cached color: one pixel on.
      (when (or (< green 256) (>= green 280))
        (+= p 4)
        (++ x)
        (when (= x width) (set x 0) (++ y))
        (set lookup (and (not= meta-mask 0) (zero? (band x meta-mask))))))
    pix)
  (var alpha false)
  (var w width) (var h height)
  (unless w
    (unless (= (read 8) 0x2f) (fail "a VP8L stream without its signature"))
    (set w (+ 1 (read 14)))
    (set h (+ 1 (read 14)))
    (set alpha (= 1 (read 1)))
    (unless (zero? (read 3)) (fail "a VP8L stream of a version past 0")))
  (check-size w h max-pixels)
  (def transforms @[])
  (var seen 0)
  (var coded-width w)
  (while (= 1 (read 1))
    (def kind (read 2))
    (when (pos? (band seen (blshift 1 kind))) (fail "a VP8L transform used twice"))
    (set seen (bor seen (blshift 1 kind)))
    (case kind
      0 (let [b (+ 2 (read 3))]
          (array/insert transforms 0 [0 coded-width b (decode-pixels (tiles coded-width b) (tiles h b) false)]))
      1 (let [b (+ 2 (read 3))]
          (array/insert transforms 0 [1 coded-width b (decode-pixels (tiles coded-width b) (tiles h b) false)]))
      2 (array/insert transforms 0 [2 coded-width 0 nil])
      3 (let [colors (+ 1 (read 8))
              b (cond (<= colors 2) 3 (<= colors 4) 2 (<= colors 16) 1 0)
              palette (buffer/new-filled 1024 0)]
          (buffer/blit palette (decode-pixels colors 1 false) 0)
          (for p 4 (* 4 colors) (put palette p (band (+ (get palette p) (get palette (- p 4))) 255)))
          (array/insert transforms 0 [3 coded-width b palette])
          (set coded-width (tiles coded-width b)))))
  (var pix (decode-pixels coded-width h true))
  (each [kind tw b tdata] transforms
    (set pix (case kind
               0 (unpredict pix tw h b tdata)
               1 (uncross-color pix tw h b tdata)
               2 (add-green pix)
               3 (unindex pix tw h b tdata))))
  [pix w h alpha])

# --------------------------------------------------------------- the container

(defn- alpha-plane
  "The WIDTH x HEIGHT alpha plane of the ALPH chunk in DATA from START below END."
  [data start end width height max-pixels]
  (when (>= start end) (fail "an empty ALPH chunk"))
  (def header (get data start))
  (def size (* width height))
  (def alpha
    (case (band header 3)
      0 (do (when (< (- end start 1) size) (fail "an ALPH chunk shorter than its picture"))
          (buffer/slice data (+ start 1) (+ start 1 size)))
      1 (let [[pix] (vp8l-decode data (+ start 1) end max-pixels width height)
              plane (buffer/new-filled size 0)]
          (for i 0 size (put plane i (get pix (+ 1 (* 4 i)))))
          plane)
      (fail "an ALPH chunk compressed by method " (band header 3))))
  (def filter (band (brshift header 2) 3))
  (unless (zero? filter)
    (defn add [i value] (put alpha i (band (+ (get alpha i) value) 255)))
    (for i 1 width (add i (get alpha (- i 1))))
    (var row width)
    (while (< row size)
      (add row (get alpha (- row width)))
      (for i (+ row 1) (+ row width)
        (add i (case filter
                 1 (get alpha (- i 1))
                 2 (get alpha (- i width))
                 (max 0 (min 255 (- (+ (get alpha (- i 1)) (get alpha (- i width)))
                                    (get alpha (- i width 1))))))))
      (+= row width)))
  alpha)

(defn- chunks
  "The RIFF chunks in DATA from START below END: an array of [fourcc start end]."
  [data start end]
  (def out @[])
  (var at start)
  (while (<= (+ at 8) end)
    (def size (le data (+ at 4) 4))
    (array/push out [(string/slice data at (+ at 4)) (+ at 8) (min end (+ at 8 size))])
    (set at (+ at 8 size (band size 1))))
  out)

(defn- frame
  "The picture of CHUNKS (an optional ALPH, then VP8 or VP8L) of DATA, which
  must be WIDTH x HEIGHT: 4 bytes R G B A a pixel."
  [data chs width height max-pixels]
  (var alpha nil)
  (var result nil)
  (each [id start end] chs
    (unless result
      (case id
        "ALPH" (set alpha [start end])
        "VP8 " (let [[yp up vp w h ys uvs] (vp8-decode data start end max-pixels)]
                 (unless (and (= w width) (= h height))
                   (fail "a VP8 frame of " w "x" h " in a canvas of " width "x" height))
                 (def pix (yuv-to-rgb yp up vp w h ys uvs 4))
                 (when alpha
                   (def plane (alpha-plane data (alpha 0) (alpha 1) w h max-pixels))
                   (for i 0 (* w h) (put pix (+ 3 (* 4 i)) (get plane i))))
                 (set result pix))
        "VP8L" (let [[pix w h] (vp8l-decode data start end max-pixels)]
                 (unless (and (= w width) (= h height))
                   (fail "a VP8L picture of " w "x" h " in a canvas of " width "x" height))
                 (set result pix)))))
  (or result (fail "a WebP frame with no VP8 or VP8L picture")))

(defn- picture
  "PIX, 4 bytes a pixel, as `decode` answers it: whole with ALPHA, else R G B."
  [pix width height alpha]
  (if alpha [width height 4 pix]
    (let [out (buffer/new-filled (* 3 width height) 0)]
      (var p 0) (var o 0)
      (def n (length pix))
      (while (< p n)
        (put out o (get pix p)) (put out (+ o 1) (get pix (+ p 1))) (put out (+ o 2) (get pix (+ p 2)))
        (+= p 4) (+= o 3))
      [width height 3 out])))

(defn decode
  "The picture in BYTES, a WebP file: [width height channels data], DATA
  row-major samples, 3 a pixel (R G B) or 4 (R G B and straight alpha) when
  the file says it has alpha. Of an animation, its first frame on the
  canvas. MAX-PIXELS, when given, refuses a larger canvas from its header.
  Raises a string saying why on bytes it cannot read."
  [data &opt max-pixels]
  (def n (length data))
  (unless (and (>= n 20) (= "RIFF" (string/slice data 0 4)) (= "WEBP" (string/slice data 8 12)))
    (fail "bytes that open no RIFF WEBP file"))
  (def end (min n (+ 8 (le data 4 4))))
  (def chs (chunks data 12 end))
  (when (empty? chs) (fail "a WebP file of no chunks"))
  (def [id start chunk-end] (chs 0))
  (case id
    "VP8 " (let [[yp up vp w h ys uvs] (vp8-decode data start chunk-end max-pixels)]
             [w h 3 (yuv-to-rgb yp up vp w h ys uvs 3)])
    "VP8L" (let [[pix w h alpha] (vp8l-decode data start chunk-end max-pixels)]
             (picture pix w h alpha))
    "VP8X" (do
             (when (< (- chunk-end start) 10) (fail "a VP8X chunk shorter than 10 bytes"))
             (def flags (get data start))
             (def alpha-flag (pos? (band flags 16)))
             (def width (+ 1 (le data (+ start 4))))
             (def height (+ 1 (le data (+ start 7))))
             (def rest (slice chs 1))
             (check-size width height max-pixels)
             (if (pos? (band flags 2))
               (let [anmf (or (find |(= "ANMF" ($ 0)) rest) (fail "an animated WebP with no frame"))
                     [_ fstart fend] anmf]
                 (when (< (- fend fstart) 16) (fail "an ANMF chunk shorter than its header"))
                 (def x (* 2 (le data fstart)))
                 (def y (* 2 (le data (+ fstart 3))))
                 (def fw (+ 1 (le data (+ fstart 6))))
                 (def fh (+ 1 (le data (+ fstart 9))))
                 (when (or (> (+ x fw) width) (> (+ y fh) height)) (fail "an animation frame outside its canvas"))
                 (def pix (frame data (chunks data (+ fstart 16) fend) fw fh max-pixels))
                 (def canvas (buffer/new-filled (* 4 width height) 0))
                 (for row 0 fh
                   (buffer/blit canvas pix (* 4 (+ (* (+ y row) width) x)) (* 4 row fw) (* 4 (+ row 1) fw)))
                 (picture canvas width height alpha-flag))
               # libwebp's has_alpha: the flag, or an ALPH chunk without it.
               (picture (frame data rest width height max-pixels) width height
                        (or alpha-flag (truthy? (find |(= "ALPH" ($ 0)) rest))))))
    (fail "a WebP whose first chunk is " (string/format "%q" id) ", not VP8, VP8L or VP8X")))

# ---------------------------------------------------------------------------
# Go's license, for the parts ported from golang.org/x/image:
#
# Copyright 2009 The Go Authors.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions are
# met:
#
#    * Redistributions of source code must retain the above copyright
# notice, this list of conditions and the following disclaimer.
#    * Redistributions in binary form must reproduce the above
# copyright notice, this list of conditions and the following disclaimer
# in the documentation and/or other materials provided with the
# distribution.
#    * Neither the name of Google LLC nor the names of its
# contributors may be used to endorse or promote products derived from
# this software without specific prior written permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
# "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
# LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
# A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
# OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
# SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
# LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
# DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
# THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
# (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
# OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
