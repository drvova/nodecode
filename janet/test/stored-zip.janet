# stored-zip.janet -- a zip of stored entries, written for the tests: a
# release .zip where no zip tool runs (wine), and names no zip tool writes.
#
# SPDX-License-Identifier: MIT

(import /nodecode/image/zlib)

(defn stored-zip
  "PAIRS ([name content] ...) as a zip of stored entries."
  [pairs]
  (def out @"")
  (def cd @"")
  (defn u16 [b v] (buffer/push-byte b (band v 255) (band (brshift v 8) 255)))
  (defn u32 [b v] (buffer/push-byte b (% v 256) (% (div v 256) 256) (% (div v 65536) 256) (% (div v 16777216) 256)))
  (each [name data] pairs
    (def off (length out))
    (def crc (zlib/crc32 data))
    (buffer/push out "PK\x03\x04") (u16 out 20) (u16 out 0) (u16 out 0) (u32 out 0)
    (u32 out crc) (u32 out (length data)) (u32 out (length data)) (u16 out (length name)) (u16 out 0)
    (buffer/push out name data)
    (buffer/push cd "PK\x01\x02") (u16 cd 20) (u16 cd 20) (u16 cd 0) (u16 cd 0) (u32 cd 0)
    (u32 cd crc) (u32 cd (length data)) (u32 cd (length data)) (u16 cd (length name))
    (u16 cd 0) (u16 cd 0) (u16 cd 0) (u16 cd 0) (u32 cd 0) (u32 cd off)
    (buffer/push cd name))
  (def cd-off (length out))
  (buffer/push out cd "PK\x05\x06") (u16 out 0) (u16 out 0) (u16 out (length pairs)) (u16 out (length pairs))
  (u32 out (length cd)) (u32 out cd-off) (u16 out 0)
  out)
