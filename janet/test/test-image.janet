# test-image.janet -- the image codecs, fit-image, look's fitting, and the
# terminal's picture escapes.
#
# SPDX-License-Identifier: MIT
#
# The PNG, EXIF and arithmetic-JPEG fixtures are upstream's
# (test/engine/image/image-fit-test.lisp); the files under test/fixtures/
# were written by PIL (Pillow 13, libjpeg-turbo, libwebp), each beside the
# samples PIL decodes from it (.rgb, .rgba or .l), which the decoders here
# must reproduce exactly.

(use /test/harness)
(import /nodecode/util)
(import /nodecode/exec)
(import /nodecode/image/zlib)
(import /nodecode/image/media)
(import /nodecode/image/jpeg)
(import /nodecode/image/gif)
(import /nodecode/image/webp)
(import /nodecode/image/fit)
(import /nodecode/image/term)
(import /nodecode/sys)

(def home (scratch-home "image"))
(def fixtures (util/path-join (os/cwd) "test/fixtures"))

(defn hex-bytes [h]
  (def out @"")
  (for i 0 (div (length h) 2) (buffer/push-byte out (scan-number (string/slice h (* 2 i) (+ 2 (* 2 i))) 16)))
  out)

(defn test-pixels
  "WIDTH x HEIGHT pixels of CHANNELS samples, each (SAMPLE x y k)."
  [width height channels sample]
  (def px (fit/pixels width height channels))
  (def d (px :data))
  (for y 0 height (for x 0 width (for k 0 channels
    (put d (+ k (* channels (+ x (* y width)))) (sample x y k)))))
  px)

(defn pixel-at [px x y]
  (def c (px :channels))
  (def at (* c (+ x (* y (px :width)))))
  (seq [k :range [0 c]] (get (px :data) (+ at k))))

(defn near [expected actual &opt slack]
  (default slack 12)
  (and (= (length expected) (length actual))
       (all |(<= (math/abs (- $0 $1)) slack) expected actual)))

(defn photo-pixels
  "RGB pixels as a camera takes them: smooth light, fine grain."
  [width height]
  (var state 1)
  (test-pixels width height 3
               (fn [x y k]
                 # state * 1103515245 + 12345 mod 2^31, split to stay exact in doubles
                 (set state (% (+ (* (% (* state 16838) 32768) 65536) (* state 20077) 12345) 2147483648))
                 (max 0 (min 255 (+ (div (* 200 (+ x y (* 9 k))) (+ width height 27))
                                    (- (% (div state 65536) 32) 16)))))))

(defn flat-pixels
  "RGB pixels as a diagram draws them: four flat quarters."
  [width height]
  (test-pixels width height 3
               (fn [x y k]
                 ((if (< x (div width 2))
                    (if (< y (div height 2)) [255 255 255] [20 60 200])
                    (if (< y (div height 2)) [240 40 40] [0 0 0])) k))))

(def one-pixel-png
  (string/from-bytes 137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 1 0 0 0 1 8 6
                     0 0 0 31 21 196 137 0 0 0 13 73 68 65 84 120 156 99 248 207 192 240
                     31 0 5 0 1 255 137 153 61 29 0 0 0 0 73 69 78 68 174 66 96 130))

(def bomb (let [b (buffer one-pixel-png)] (buffer/blit b (string/from-bytes 0 0 117 48 0 0 117 48) 16) b))

(def fit-images
  (table
   "jpeg-colour" "/9j/4AAQSkZJRgABAQAAAQABAAD/2wBDAAIBAQEBAQIBAQECAgICAgQDAgICAgUEBAMEBgUGBgYFBgYGBwkIBgcJBwYGCAsICQoKCgoKBggLDAsKDAkKCgr/2wBDAQICAgICAgUDAwUKBwYHCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgr/wAARCAAIABADAREAAhEBAxEB/8QAHwAAAQUBAQEBAQEAAAAAAAAAAAECAwQFBgcICQoL/8QAtRAAAgEDAwIEAwUFBAQAAAF9AQIDAAQRBRIhMUEGE1FhByJxFDKBkaEII0KxwRVS0fAkM2JyggkKFhcYGRolJicoKSo0NTY3ODk6Q0RFRkdISUpTVFVWV1hZWmNkZWZnaGlqc3R1dnd4eXqDhIWGh4iJipKTlJWWl5iZmqKjpKWmp6ipqrKztLW2t7i5usLDxMXGx8jJytLT1NXW19jZ2uHi4+Tl5ufo6erx8vP09fb3+Pn6/8QAHwEAAwEBAQEBAQEBAQAAAAAAAAECAwQFBgcICQoL/8QAtREAAgECBAQDBAcFBAQAAQJ3AAECAxEEBSExBhJBUQdhcRMiMoEIFEKRobHBCSMzUvAVYnLRChYkNOEl8RcYGRomJygpKjU2Nzg5OkNERUZHSElKU1RVVldYWVpjZGVmZ2hpanN0dXZ3eHl6goOEhYaHiImKkpOUlZaXmJmaoqOkpaanqKmqsrO0tba3uLm6wsPExcbHyMnK0tPU1dbX2Nna4uPk5ebn6Onq8vP09fb3+Pn6/9oADAMBAAIRAxEAPwD5nr+dz/ZA+a6/6GD/AAvP/9k="
   "jpeg-exif-6-intel" "/9j/4AAQSkZJRgABAQAAAQABAAD/4QAiRXhpZgAATU0AKgAAAAgAAQESAAMAAAABAAYAAAAAAAD/2wBDAAIBAQEBAQIBAQECAgICAgQDAgICAgUEBAMEBgUGBgYFBgYGBwkIBgcJBwYGCAsICQoKCgoKBggLDAsKDAkKCgr/2wBDAQICAgICAgUDAwUKBwYHCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgr/wAARCAAIABADAREAAhEBAxEB/8QAHwAAAQUBAQEBAQEAAAAAAAAAAAECAwQFBgcICQoL/8QAtRAAAgEDAwIEAwUFBAQAAAF9AQIDAAQRBRIhMUEGE1FhByJxFDKBkaEII0KxwRVS0fAkM2JyggkKFhcYGRolJicoKSo0NTY3ODk6Q0RFRkdISUpTVFVWV1hZWmNkZWZnaGlqc3R1dnd4eXqDhIWGh4iJipKTlJWWl5iZmqKjpKWmp6ipqrKztLW2t7i5usLDxMXGx8jJytLT1NXW19jZ2uHi4+Tl5ufo6erx8vP09fb3+Pn6/8QAHwEAAwEBAQEBAQEBAQAAAAAAAAECAwQFBgcICQoL/8QAtREAAgECBAQDBAcFBAQAAQJ3AAECAxEEBSExBhJBUQdhcRMiMoEIFEKRobHBCSMzUvAVYnLRChYkNOEl8RcYGRomJygpKjU2Nzg5OkNERUZHSElKU1RVVldYWVpjZGVmZ2hpanN0dXZ3eHl6goOEhYaHiImKkpOUlZaXmJmaoqOkpaanqKmqsrO0tba3uLm6wsPExcbHyMnK0tPU1dbX2Nna4uPk5ebn6Onq8vP09fb3+Pn6/9oADAMBAAIRAxEAPwD5nr+dz/ZA+a6/6GD/AAvP/9k="
   "jpeg-exif-8-motorola" "/9j/4QAiRXhpZgAATU0AKgAAAAgAAQESAAMAAAABAAgAAAAAAAD/4AAQSkZJRgABAQAAAQABAAD/2wBDAAIBAQEBAQIBAQECAgICAgQDAgICAgUEBAMEBgUGBgYFBgYGBwkIBgcJBwYGCAsICQoKCgoKBggLDAsKDAkKCgr/2wBDAQICAgICAgUDAwUKBwYHCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgr/wAARCAAIABADAREAAhEBAxEB/8QAHwAAAQUBAQEBAQEAAAAAAAAAAAECAwQFBgcICQoL/8QAtRAAAgEDAwIEAwUFBAQAAAF9AQIDAAQRBRIhMUEGE1FhByJxFDKBkaEII0KxwRVS0fAkM2JyggkKFhcYGRolJicoKSo0NTY3ODk6Q0RFRkdISUpTVFVWV1hZWmNkZWZnaGlqc3R1dnd4eXqDhIWGh4iJipKTlJWWl5iZmqKjpKWmp6ipqrKztLW2t7i5usLDxMXGx8jJytLT1NXW19jZ2uHi4+Tl5ufo6erx8vP09fb3+Pn6/8QAHwEAAwEBAQEBAQEBAQAAAAAAAAECAwQFBgcICQoL/8QAtREAAgECBAQDBAcFBAQAAQJ3AAECAxEEBSExBhJBUQdhcRMiMoEIFEKRobHBCSMzUvAVYnLRChYkNOEl8RcYGRomJygpKjU2Nzg5OkNERUZHSElKU1RVVldYWVpjZGVmZ2hpanN0dXZ3eHl6goOEhYaHiImKkpOUlZaXmJmaoqOkpaanqKmqsrO0tba3uLm6wsPExcbHyMnK0tPU1dbX2Nna4uPk5ebn6Onq8vP09fb3+Pn6/9oADAMBAAIRAxEAPwD5nr+dz/ZA+a6/6GD/AAvP/9k="
   "jpeg-arithmetic" "/9j/4AAQSkZJRgABAQAAAQABAAD/2wBDAAMCAgICAgMCAgIDAwMDBAYEBAQEBAgGBgUGCQgKCgkICQkKDA8MCgsOCwkJDRENDg8QEBEQCgwSExIQEw8QEBD/2wBDAQMDAwQDBAgEBAgQCwkLEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBD/yQARCAAIABADAREAAhEBAxEB/8wACgAQEAUBEBEF/9oADAMBAAIRAxEAPwD/AM/wDqQM1Aj/2Q=="))

(defn fit-fixture [name] (util/base64-decode (fit-images name)))

(defn refusal [f]
  (try (do (f) nil) ([e] (fit/unfit-reason e))))

(deftest "zlib inflates what it deflates, and Python's"
  (def text (string/repeat "the quick brown fox jumps over the lazy dog 0123456789 " 200))
  (check (= text (string (zlib/inflate (zlib/deflate text)))) "round trip")
  (def noise (buffer/new 5000))
  (var s 7)
  (repeat 5000 (set s (% (+ (* s 75) 74) 65537)) (buffer/push-byte noise (% s 256)))
  (check (= (string noise) (string (zlib/inflate (zlib/deflate noise)))) "round trip, incompressible")
  (check (= "" (string (zlib/inflate (zlib/deflate "")))) "nothing")
  # zlib.compress(b"hello hello hello hello", 9): a fixed-Huffman stream
  (check (= "hello hello hello hello"
            (string (zlib/inflate (hex-bytes "78dacb48cdc9c957c8402701680308b1")))) "Python's")
  (check (= 0x0d4a1185 (zlib/crc32 "hello world")) "CRC-32")
  (check (= 0x1a0b045d (zlib/adler32 "hello world")) "Adler-32"))

(deftest "png reader opens each kind upstream's fixtures cover"
  (each [name png w h c samples]
    [
   ["gray-1" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADAQAAAABzTfhVAAAADklEQVR42mMIYPzBFAEABN4BpK+fRL0AAAAASUVORK5CYII=" 5 3 1
    "00ff00ff00ffffffffff00ff00ff00"]
   ["gray-2" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADAgAAAAA07YKFAAAAEUlEQVR42mOwZGAMfc0U4wAACCoCGSJWQr4AAAAASUVORK5CYII=" 5 3 1
    "00ffaa55005555555555aaff0055aa"]
   ["gray-4" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADBAAAAAC7rXclAAAAFElEQVR42mNgzjzAGFlRzxRWMQEAFVMD3rRbpvQAAAAASUVORK5CYII=" 5 3 1
    "00336699cc5599dd1155aaff4499ee"]
   ["gray-8" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADCAAAAAB+XZokAAAAFklEQVR42mPgNQqvWciYoQoETNEgAAAm7AR6tvH/dwAAAABJRU5ErkJggg==" 5 3 1
    "0d32577ca1688db2d7fcc3e80d3257"]
   ["gray-16-trns" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADEAAAAAAuzUZnAAAAAnRSTlONKM0Lg8QAAAAeSURBVHjaY+BlMOIOF6tRXKjDmCGryg2BTNGyMAgAW9oFwtaeRlMAAAAASUVORK5CYII=" 5 3 4
    "0d0d0dff323232ff575757ff7c7c7cffa1a1a1ff686868ff8d8d8d00b2b2b2ffd7d7d7fffcfcfcffc3c3c3ffe8e8e8ff0d0d0dff323232ff575757ff"]
   ["rgb-8" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADCAIAAADUVFKvAAAAGElEQVR42mPgEmE1EmGNEmFtEmFdJcLKyBXFqsEhk58eAAAAGElEQVQgB0dMDG4MDG5yDG42DG5RDG4VAIv4Bk7z/xc6AAAAAElFTkSuQmCC" 5 3 3
    "0a14053214055a1405821405aa14050a5a05325a235a5a41825a5faa5a7d0aa00532a0415aa07d82a0b9aaa0f5"]
   ["rgb-16" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADEAIAAACExI7sAAAASElEQVR42mPgYhQxZk014hCxYs2J4hdxZC1uEhPxYK1aJSviz9rIyMUSZcaaocHOwC7HjkkyMTC7MTMwg0g5MGkDJqPAZAUzAGMiC0Du8nUJAAAAAElFTkSuQmCC" 5 3 3
    "0a14053214055a1405821405aa14050a5a05325a235a5a41825a5faa5a7d0aa00532a0415aa07d82a0b9aaa0f5"]
   ["rgb-8-trns" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADCAIAAADUVFKvAAAABnRSTlMAWgAUAAV3QC/YAAAAMElEQVR42mPgEmE1EmGNEmFtEmFdJcLKyBXFqsEgB0dMDG4MDG5yDG42DG5RDG4VAIv4Bk7/RHExAAAAAElFTkSuQmCC" 5 3 4
    "0a1405ff321405ff5a140500821405ffaa1405ff0a5a05ff325a23ff5a5a41ff825a5fffaa5a7dff0aa005ff32a041ff5aa07dff82a0b9ffaaa0f5ff"]
   ["palette-1" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADAQMAAABh+Fe7AAAABlBMVEUAAAANOVtfgi9aAAAADklEQVR42mMIYFzBtAIABD4BpCPmtzEAAAAASUVORK5CYII=" 5 3 3
    "0000000d395b0000000d395b0000000d395b0000000d395b0000000d395b0000000d395b0000000d395b000000"]
   ["palette-2-trns" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADAgMAAAAmWC1rAAAADFBMVEUAAAANOVsacrYnqxF88bN7AAAAA3RSTlMAgMhUShYXAAAAEUlEQVR42mOwZGD0+8Tk6gAAB/UCAmjO8aQAAAAASUVORK5CYII=" 5 3 4
    "0000000027ab11ff1a72b6c80d395b80000000000d395b800000000027ab11ff1a72b6c80d395b801a72b6c80d395b800000000027ab11ff1a72b6c8"]
   ["palette-4" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADBAMAAACpGNjLAAAAMFBMVEUAAAANOVsacrYnqxE05GxBHcdOViJbj31oyNh1ATOCOo6Pc+mcrESp5Z+2HvrDV1UYW4LCAAAAFElEQVR42mNgzjzAKJIWxiQoKAAAEBoCMsexgMQAAAAASUVORK5CYII=" 5 3 3
    "00000027ab114e56227501339cac440d395b34e46c5b8f7d823a8ea9e59f1a72b6411dc768c8d88f73e9b61efa"]
   ["palette-8-trns" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADCAMAAABs6DXKAAAAPFBMVEUAAAANOVsacrYnqxE05GxBHcdOViJbj31oyNh1ATOCOo6Pc+mcrESp5Z+2HvrDV1XQkLDdyQvqAmb3O8GE2MtxAAAAA3RSTlMAgMhUShYXAAAAFklEQVR42mNgYGbj5GFkZAYCJkYQAAACTgA0phKdVQAAAABJRU5ErkJggg==" 5 3 4
    "0000000027ab11ff4e5622ff750133ff9cac44ff0d395b8034e46cff5b8f7dff823a8effa9e59fff1a72b6c8411dc7ff68c8d8ff8f73e9ffb61efaff"]
   ["gray-alpha-8" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADCAQAAADxPw1zAAAAHklEQVR42mPg1TCKCu+p2bfwA2OGm6oRBDJFy8EgAKN5CNpugrDlAAAAAElFTkSuQmCC" 5 3 4
    "0d0d0d283232325a5757578c7c7c7cbea1a1a1f0686868468d8d8d78b2b2b2aad7d7d7dcfcfcfc0ec3c3c364e8e8e8960d0d0dc8323232fa5757572c"]
   ["gray-alpha-16" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADEAQAAAChr9EwAAAALklEQVR42mPgZdBgMOKOYg0X6+GqUdzHv1Dngwhjhqwbpyq3ESsyZoqWleNExwBvVAqetReqHwAAAABJRU5ErkJggg==" 5 3 4
    "0d0d0d283232325a5757578c7c7c7cbea1a1a1f0686868468d8d8d78b2b2b2aad7d7d7dcfcfcfc0ec3c3c364e8e8e8960d0d0dc8323232fa5757572c"]
   ["rgba-8" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADCAYAAABbNsX4AAAAOElEQVR42mPgEmHVMBJhjYoSYe1pEmHdt0qE9QMjVxSrmwaDnBEyZmJwY5BjcJMDYhsgjgLiCjkAY7sKrp9t9/QAAAAASUVORK5CYII=" 5 3 4
    "0a1405283214055a5a14058c821405beaa1405f00a5a0546325a23785a5a41aa825a5fdcaa5a7d0e0aa0056432a041965aa07dc882a0b9faaaa0f52c"]
   ["rgba-16" "iVBORw0KGgoAAAANSUhEUgAAAAUAAAADEAYAAAALphm7AAAAWklEQVR42mPgYhQxZk3VYDDiELFizYlijeIXcWQt7uFqEhPxYK3ax79KVsSftfGDCCMXS5QZa4YbpwY7A7scuxErLpqJgdmNmYFZjhNEy0FpGygdBaUrmOU4AZu7EBxhn7Q6AAAAAElFTkSuQmCC" 5 3 4
    "0a1405283214055a5a14058c821405beaa1405f00a5a0546325a23785a5a41aa825a5fdcaa5a7d0e0aa0056432a041965aa07dc882a0b9faaaa0f52c"]
   ["adam7-rgba-8" "iVBORw0KGgoAAAANSUhEUgAAAAoAAAAFCAYAAAELY03+AAAAtElEQVR42mPgEmHV8BJh3cG4SoT1AyOXDuuCBQwPToAwc5QIa89ZLmY+FgaJDxUMQBFGrgWsKQEMFSiYwUiENapJhHXfJRFWJSUR1rYiEdZXjEYLHKehq2Ri6LGxYejZAsQ6QLwEiGVsmLiiWN2MopQroqIcVzVFxd9ZFVXLdylqtsOvqJ1FSlHXl3hFfb1WFCXMwcy6kzlexM3bXMQtE4jbgVgViJ2BONF8itt/IC0LxLvNAc3TQEk3Hky+AAAAAElFTkSuQmCC" 10 5 4
    "0a1405283214055a5a14058c821405beaa1405f0d2140522fa140554221405864a1405b8721405ea0a5a0546325a23785a5a41aa825a5fdcaa5a7d0ed25a9b40fa5ab972225ad7a44a5af5d6725a13080aa0056432a041965aa07dc882a0b9faaaa0f52cd2a0315efaa06d9022a0a9c24aa0e5f472a021260ae6058232e65fb45ae6b9e682e61318aae66d4ad2e6c77cfae621ae22e67be04ae6d51272e62f440a2c05a0322c7dd25a2cf504822c6d36aa2ce568d22c5d9afa2cd5cc222c4dfe4a2cc530722c3d62"]
   ["adam7-gray-1" "iVBORw0KGgoAAAANSUhEUgAAAAMAAAACAQAAAAHCCGshAAAAEElEQVR42mNgYGZgaGB6AAACfgFmiCpfmwAAAABJRU5ErkJggg==" 3 2 1
    "00ff00ffffff"]
   ["adam7-palette-4-trns" "iVBORw0KGgoAAAANSUhEUgAAAAoAAAAHBAMAAAG0hfHGAAAAMFBMVEUAAAANOVsacrYnqxE05GxBHcdOViJbj31oyNh1ATOCOo6Pc+mcrESp5Z+2HvrDV1UYW4LCAAAAA3RSTlMAgMhUShYXAAAAPklEQVR42mPgYDzA6NDAnMTiwqixZw+Ti4sDg+XXDYzRe3YyKSkpMCe+z2YSqbpgNodZx8XmiAuLkpJSmhAAkd8PQXROAi0AAAAASUVORK5CYII=" 10 7 4
    "0000000027ab11ff4e5622ff750133ff9cac44ffc35755ff1a72b6c8411dc7ff68c8d8ff8f73e9ff0d395b8034e46cff5b8f7dff823a8effa9e59fff0000000027ab11ff4e5622ff750133ff9cac44ff1a72b6c8411dc7ff68c8d8ff8f73e9ffb61efaff0d395b8034e46cff5b8f7dff823a8effa9e59fff27ab11ff4e5622ff750133ff9cac44ffc35755ff1a72b6c8411dc7ff68c8d8ff8f73e9ffb61efaff34e46cff5b8f7dff823a8effa9e59fff0000000027ab11ff4e5622ff750133ff9cac44ffc35755ff411dc7ff68c8d8ff8f73e9ffb61efaff0d395b8034e46cff5b8f7dff823a8effa9e59fff000000004e5622ff750133ff9cac44ffc35755ff1a72b6c8411dc7ff68c8d8ff8f73e9ffb61efaff0d395b80"]
   ["adam7-gray-alpha-16" "iVBORw0KGgoAAAANSUhEUgAAAAkAAAADEAQAAAHMlAEoAAAAaUlEQVR42mPgZdBgMI3YocG4UOeDCHO4WA/XAXM+ScbDVilCXmIpXMiYwYg7irVGcR//MXMlSQHfNmXGF67TxJFVMGXIunH2alTwbTJeJXzd7o7EH08+WcUQByW3+CL17KwlOhNKrxkCAHr8H8C4+FRGAAAAAElFTkSuQmCC" 9 3 4
    "0d0d0d283232325a5757578c7c7c7cbea1a1a1f0c6c6c622ebebeb5410101086353535b8686868468d8d8d78b2b2b2aad7d7d7dcfcfcfc0e21212140464646726b6b6ba4909090d6c3c3c364e8e8e8960d0d0dc8323232fa5757572c7c7c7c5ea1a1a190c6c6c6c2ebebebf4"]]
    (def px (try (fit/png-pixels (util/base64-decode png)) ([e] (eprint name ": " e) nil)))
    (check (and px (= w (px :width)) (= h (px :height)) (= c (px :channels))
                (= (string (hex-bytes samples)) (string (px :data))))
           name)))

(deftest "png writer reads back as its own pixels"
  (each channels [1 3 4]
    (def px (test-pixels 7 5 channels (fn [x y k] (% (+ (* x 37) (* y 11) (* k 90) (* x y k)) 256))))
    (def back (fit/png-pixels (fit/pixels-png px)))
    (check (= channels (back :channels)))
    (check (= (string (px :data)) (string (back :data))) (string channels " channels")))
  (def png (fit/pixels-png (test-pixels 1 1 4 (fn [&] 0))))
  (check (= (string/slice one-pixel-png 0 33) (string/slice png 0 33)) "the signature and IHDR, CRC and all")
  (check (= (string/slice one-pixel-png -13) (string/slice png -13)) "and IEND"))

(defn fixture [name] (slurp (util/path-join fixtures name)))

(deftest "jpeg, gif and webp decode as PIL decodes them"
  (each [name decode expect channels]
    [["photo.jpg" jpeg/decode "rgb" 3] ["photo-422-prog.jpg" jpeg/decode "rgb" 3]
     ["photo-444.jpg" jpeg/decode "rgb" 3] ["gray-prog.jpg" jpeg/decode "l" 1]
     ["photo-rst.jpg" jpeg/decode "rgb" 3]
     ["photo.gif" gif/decode "rgb" 3] ["clear.gif" gif/decode "rgba" 4]
     ["photo.webp" webp/decode "rgb" 3] ["photo-lossless.webp" webp/decode "rgb" 3]
     ["alpha.webp" webp/decode "rgba" 4] ["palette-lossless.webp" webp/decode "rgb" 3]]
    (def [w h ch data] (try (decode (fixture name)) ([e] (eprint name ": " e) [nil nil nil nil])))
    (check (and (= 24 w) (= 16 h) (= channels ch)
                (= (string (fixture (string name "." expect))) (string data)))
           name)
    (check (deep= [24 16] (media/dimensions (fixture name))) (string name " dimensions from its header"))))

(deftest "jpeg orientation in either byte order, and turning"
  (check (= 6 (jpeg/orientation (fit-fixture "jpeg-exif-6-intel"))))
  (check (= 8 (jpeg/orientation (fit-fixture "jpeg-exif-8-motorola"))))
  (check (= 1 (jpeg/orientation (fit-fixture "jpeg-colour"))) "a JPEG naming none stands as stored")
  (each [o rows] [[1 [[1 2 3] [4 5 6]]] [2 [[3 2 1] [6 5 4]]] [3 [[6 5 4] [3 2 1]]] [4 [[4 5 6] [1 2 3]]]
                  [5 [[1 4] [2 5] [3 6]]] [6 [[4 1] [5 2] [6 3]]] [7 [[6 3] [5 2] [4 1]]] [8 [[3 6] [2 5] [1 4]]]]
    (def turned (fit/orient-pixels (test-pixels 3 2 1 (fn [x y k] (+ 1 x (* 3 y)))) o))
    (check (deep= (seq [y :range [0 (turned :height)]] (seq [x :range [0 (turned :width)]] (first (pixel-at turned x y))))
                  (map |(array ;$) rows))
           (string "orientation " o)))
  (check (string/find "arithmetic" (or (refusal |(jpeg/decode (fit-fixture "jpeg-arithmetic"))) ""))
         "arithmetic coding is refused, by name"))

(deftest "jpeg encoder writes what the decoder reads back"
  (def photo (photo-pixels 40 24))
  (def [w h ch data] (jpeg/decode (jpeg/encode photo 90)))
  (check (and (= 40 w) (= 24 h) (= 3 ch)))
  (var worst 0)
  (for i 0 (length data) (set worst (max worst (math/abs (- (data i) ((photo :data) i))))))
  (check (< worst 40) (string "within the quantization's error: " worst))
  (check (< (length (jpeg/encode photo 40)) (length (jpeg/encode photo 80))) "lower quality, fewer bytes"))

(deftest "shrink is by area with alpha premultiplied"
  (def row (test-pixels 3 1 1 (fn [x y k] ([0 90 255] x))))
  (check (= "\x1E\xC8" (string ((fit/shrink-pixels row 2 1) :data))) "each pixel by the part it covers")
  (def pair (test-pixels 2 1 4 (fn [x y k] ((if (zero? x) [255 0 0 255] [0 255 0 0]) k))))
  (check (= (string/from-bytes 255 0 0 128) (string ((fit/shrink-pixels pair 1 1) :data))))
  (check (deep= [2000 1500] (fit/fit-size 4000 3000 2000)))
  (check (deep= [800 600] (fit/fit-size 800 600 2000)))
  (check (deep= [2000 1] (fit/fit-size 9000 1 2000)) "never shrunk to nothing"))

(deftest "fit-image sends what fits as itself"
  (def [b kind w h] (fit/fit-image one-pixel-png))
  (check (= b one-pixel-png) "the very bytes")
  (check (and (= kind "image/png") (= w 1) (= h 1))))

(deftest "fit-image sends a photo as jpeg and a diagram as png"
  (def [b kind w h] (fit/fit-image (fit/pixels-png (photo-pixels 64 48)) :max-side 32))
  (check (= kind "image/jpeg") "a photo goes as the smaller JPEG")
  (check (and (= w 32) (= h 24) (deep= [32 24] (media/dimensions b))))
  (def [b2 kind2 w2 h2] (fit/fit-image (fit/pixels-png (flat-pixels 64 48)) :max-side 32))
  (check (= kind2 "image/png") "a flat picture as the smaller PNG")
  (check (and (= w2 32) (= h2 24)))
  (check (= (string ((flat-pixels 32 24) :data)) (string ((fit/png-pixels b2) :data)))))

(deftest "fit-image turns a photo upright by its exif orientation"
  (def [b kind w h] (fit/fit-image (fit-fixture "jpeg-exif-6-intel") :max-side 8))
  (check (and (= w 4) (= h 8)))
  (def px (fit/image-pixels b kind))
  (check (near [230 30 30] (pixel-at px 2 1)) "red on top")
  (check (near [30 30 230] (pixel-at px 2 6)) "blue below")
  (def [b8 kind8 w8 h8] (fit/fit-image (fit-fixture "jpeg-exif-8-motorola") :max-side 8))
  (check (and (= w8 4) (= h8 8)))
  (check (near [30 30 230] (pixel-at (fit/image-pixels b8 kind8) 2 1)) "blue on top"))

(deftest "fit-image trades quality and then size for bytes"
  (def photo (photo-pixels 40 40))
  (def png (fit/pixels-png photo))
  (def at55 (jpeg/encode photo 55))
  (def [b kind w] (fit/fit-image png :max-bytes (length at55)))
  (check (= (string at55) (string b)) "the first quality that fits, at full size")
  (check (and (= kind "image/jpeg") (= w 40)))
  (def limit (div (length (jpeg/encode photo 40)) 2))
  (def [b2 kind2 w2 h2] (fit/fit-image png :max-bytes limit))
  (check (<= (length b2) limit) "under the bytes")
  (check (< w2 40) "by shrinking")
  (check (= w2 h2) "the shape kept")
  (check (= w2 ((fit/image-pixels b2 kind2) :width)) "opening at the size it says"))

(deftest "fit-image refuses what cannot fit"
  (check (string/find "not even one pixel"
                      (or (refusal |(fit/fit-image (fit/pixels-png (photo-pixels 8 8)) :max-side 4 :max-bytes 10)) "")))
  (def reason (or (refusal |(fit/fit-image bomb)) ""))
  (check (string/find "30,000x30,000" reason) reason)
  (check (string/find "pixels one image is opened at" reason) reason)
  (check (string/find "open no PNG, JPEG, GIF or WebP" (or (refusal |(fit/fit-image "\x01\x02\x03\x04")) ""))))

(deftest "fit-image sends what it cannot open whole or through a transcoder"
  (def arithmetic (fit-fixture "jpeg-arithmetic"))
  (def wide (buffer arithmetic))
  (buffer/blit wide "\x23\x28" (+ 7 (string/find "\xFF\xC9" arithmetic)))
  (def saved (array/slice media/png-transcoders))
  (defer (do (array/clear media/png-transcoders) (array/concat media/png-transcoders saved))
    (array/clear media/png-transcoders)
    (def [b kind w h] (fit/fit-image arithmetic :max-side 8))
    (check (= b arithmetic) "within what a provider takes whole")
    (check (and (= kind "image/jpeg") (= w 16) (= h 8)))
    (def reason (or (refusal |(fit/fit-image wide)) ""))
    (check (string/find "no ImageMagick, ffmpeg or sips here opens it" reason) reason)
    (def picture (util/path-join home "fit-transcoded.png"))
    (spit picture (fit/pixels-png (flat-pixels 16 8)))
    # The stand-in transcoder copies a ready picture: cp, and on Windows
    # (no cp there) a janet script doing the same.
    (def copier (util/path-join home "copy.janet"))
    (spit copier "(defn main [_ from to] (spit to (slurp from)))")
    (array/push media/png-transcoders
                (if util/windows? ["janet" copier picture :target] ["cp" picture :target]))
    (def [b2 kind2 w2 h2] (fit/fit-image arithmetic :max-side 8))
    (def probe-target (util/path-join home "probe-transcoded.png"))
    (def probe (util/run (if util/windows? ["janet" copier picture probe-target] ["cp" picture probe-target])))
    (check (and (= kind2 "image/png") (= w2 8) (= h2 4) (deep= [8 4] (media/dimensions b2)))
           (string/format "%j" [kind2 w2 h2 (media/dimensions b2) (util/which "janet")
                                (probe :code) (probe :err) (util/file? probe-target)]))))

(defn ev [form]
  (exec/run @{"form" form "yield_time_ms" 60000} :session-id "s-image" :cwd home))

(deftest "look sends a large image shrunk and says so"
  (spit (util/path-join home "wide.png") (fit/pixels-png (flat-pixels 2400 10)))
  (def [t e evl] (ev `(look "wide.png")`))
  (check (not e) t)
  (check (string/find "image/png 2400x10" t) t)
  (check (string/find "sent shrunk to image/png 2000x8" t) t)
  (check (string/find "; shown to you from the next round until this turn ends]" t) t)
  (def staged (first (get-in evl [:ctx :attachments] [])))
  (check (and staged (= "image/png" (staged :media_type))))
  (check (and staged (deep= [2000 8] (media/dimensions (util/base64-decode (staged :data))))))
  (spit (util/path-join home "dot.png") one-pixel-png)
  (def [t2 e2 ev2] (ev `(look "dot.png")`))
  (check (and (not e2) (string/find "image/png 1x1, 70 bytes;" t2) (not (string/find "shrunk" t2))) t2)
  (check (= one-pixel-png (string (util/base64-decode ((first (get-in ev2 [:ctx :attachments])) :data))))
         "an image within both ceilings goes as its own bytes")
  (def fact (get-in ev2 [:ctx :image]))
  (check (and fact (= "look" (fact "source")) (= "image/png" (fact "media_type"))
              (string/has-suffix? "dot.png" (fact "path")))
         "the picture's fact rides the call, for a channel card's gallery"))

(deftest "look refuses an image it cannot fit"
  (spit (util/path-join home "bomb.png") bomb)
  (def [t e evl] (ev `(look "bomb.png")`))
  (check (and e (string/find "cannot be shown" t) (string/find "pixels one image is opened at" t)) t)
  (check (empty? (get-in evl [:ctx :attachments] [])) "and stages nothing")
  (spit (util/path-join home "notes.txt") "not an image at all")
  (def [t2 e2] (ev `(look "notes.txt")`))
  (check (and e2 (string/find "is not an image this verb can show: its bytes open no PNG, JPEG, GIF or WebP" t2)) t2)
  (def ceiling (fit/limits :read-max-bytes))
  (put fit/limits :read-max-bytes 64)
  (def [t3 e3] (ev `(look "dot.png")`))
  (put fit/limits :read-max-bytes ceiling)
  (check (and e3 (string/find "70 bytes, over the 64-byte ceiling" t3)) t3))

(deftest "decoding a realistic photo, timed"
  (def photo (photo-pixels 800 600))
  (def jpg (jpeg/encode photo 85))
  (def png (fit/pixels-png photo))
  (def t0 (os/clock :monotonic))
  (def [w h] (jpeg/decode jpg))
  (def t1 (os/clock :monotonic))
  (def px (fit/png-pixels png))
  (def t2 (os/clock :monotonic))
  (def [_ kind fw fh] (fit/fit-image png :max-side 400))
  (def t3 (os/clock :monotonic))
  (eprintf "    800x600 photo: JPEG (%d bytes) decodes in %.2fs, PNG (%d bytes) in %.2fs; fit to 400 a side (%s) %.2fs"
           (length jpg) (- t1 t0) (length png) (- t2 t1) kind (- t3 t2))
  (check (and (= w 800) (= h 600) (= (px :width) 800)))
  (check (= (string (photo :data)) (string (px :data))) "the PNG round trip is lossless")
  (check (and (= fw 400) (= fh 300))))

# ------------------------------------------------------------- the terminal

(deftest "kitty: transmission in chunks, placement, deletion, queries"
  (def small (util/base64-encode one-pixel-png))
  (def [esc1 img] (term/kitty-transmit small))
  (check (and (= 1 (img :width)) (= 1 (img :height)) (= :kitty (img :protocol))))
  (check (= esc1 (string "\e_Gf=100,s=1,v=1,i=" (img :id) ";" small "\e\\")) esc1)
  (def big (string/repeat "A" 9000))
  (def [esc2 img2] (term/kitty-transmit big))
  (check (= esc2 (string "\e_Gf=100,i=" (img2 :id) ",m=1;" (string/repeat "A" 4096) "\e\\"
                         "\e_Gm=1;" (string/repeat "A" 4096) "\e\\"
                         "\e_Gm=0;" (string/repeat "A" 808) "\e\\"))
         "the keys on the first chunk alone; m=1 until the last")
  (check (= (term/place-image img 2 3 :rows 4 :columns 10 :placement-id 7)
            (string "\e[4;3H\e_Ga=p,i=" (img :id) ",p=7,c=10,r=4,C=1\e\\")))
  (check (= (term/place-image img 0 0 :rows 2 :crop-y 5 :crop-height 9)
            (string "\e[1;1H\e_Ga=p,i=" (img :id) ",r=2,y=5,h=9,C=1\e\\")))
  (check (= (term/delete-placements img 7) (string "\e_Ga=d,d=i,i=" (img :id) ",p=7\e\\")))
  (check (= term/clear-kitty-images "\e_Ga=d\e\\"))
  (check (= (term/kitty-query) "\e_Gi=1,s=1,v=1,a=q,t=d,f=24;AAAA\e\\"))
  (check (= (term/kitty-query :tmux) "") "nothing behind a multiplexer")
  (check (= term/attributes-query "\e[16t\e[>q\e[c")))

(deftest "terminal answers, protocol, cell"
  (def r (term/probe-replies "\e_Gi=1;OK\e\\\e[6;20;10t\eP>|VTE(8000)\e\\\e[?62;4;22c"))
  (check (and (r :kitty) (deep= @[62 4 22] (r :attributes)) (= "VTE(8000)" (r :name)) (deep= [10 20] (r :cell))))
  (check (not ((term/probe-replies "\e_Gi=1;EINVAL:Zero width\e\\") :kitty)) "an error is no OK")
  (check (= :kitty (term/image-protocol r :ansi)))
  (check (nil? (term/image-protocol @{} :truecolor)) "nothing until DA1 answers")
  (check (= :sixel (term/image-protocol @{:attributes [62 4]} :ansi)))
  (check (= :blocks (term/image-protocol @{:attributes [62 4]} :truecolor :tmux)) "a multiplexer's sixel bit is not taken")
  (check (= :blocks (term/image-protocol @{:attributes [62]} :ansi256)))
  (check (nil? (term/image-protocol @{:attributes [62]} :ansi)))
  (check (deep= [2 4] (term/block-cell "VTE(7800)" :term "xterm-256color")))
  (check (deep= [1 2] (term/block-cell "VTE(7600)" :term "xterm-256color")))
  (check (deep= [2 3] (term/block-cell nil :term "alacritty")))
  (check (deep= [1 2] (term/block-cell nil :term "alacritty" :mux :tmux)))
  (check (deep= [2 3] (term/block-cell nil :term "xterm" :alacritty-window "1")))
  (check (= :tmux (term/multiplexer {"TMUX" "/tmp/x"})))
  (check (= :screen (term/multiplexer {"TERM" "screen-256color"})))
  (check (= :truecolor (term/color-profile :getenv {"TERM" "xterm-kitty"})))
  (check (= :ansi256 (term/color-profile :getenv {"TERM" "xterm-256color"})))
  (check (= :none (term/color-profile :getenv {"TERM" "xterm" "NO_COLOR" "1"})))
  (check (= :none (term/color-profile :is-tty false :getenv {})))
  (check (= "38;2;255;0;0" (term/color-sgr 0xff0000 true :truecolor)))
  (check (= "48;5;196" (term/color-sgr 0xff0000 false :ansi256)))
  (check (= "91" (term/color-sgr 0xff0000 true :ansi)))
  (check (= 1 (term/preview-rows 2400 10 80)))
  (check (= 16 (term/preview-rows 800 600 80)))
  (check (= 8 (term/preview-rows nil nil 80)))
  (check (deep= [43 16] (term/kitty-box 800 600 16 76 [10 20])))
  (check (deep= [nil 16] (term/kitty-box 800 600 16 76 nil))))

(deftest "sixel, half blocks and mosaics"
  (def colors (term/raster-colors @"\xff\0\0\0\xff\0\0\0\xff\xff\xff\xff" 2 2 3))
  (check (deep= @[0xff0000 0x00ff00 0x0000ff 0xffffff] colors))
  (check (deep= @[-1 0x808080] (term/raster-colors @"\0\0\0\x7f\xff\xff\xff\x80" 2 1 4))
         "under half opaque is clear; over black otherwise")
  (def [indices palette] (term/quantize-colors colors))
  (check (= 4 (length palette)))
  (check (= (term/sixel-data indices palette 2 2)
            "\eP0;1;0q\"1;1;2;2#0;2;100;0;0#1;2;100;100;100#2;2;0;0;100#3;2;0;100;0#0@$#1?A$#2A$#3?@\e\\"))
  (def run (term/sixel-data @[0 0 0 0 0 0] @[[0 0 0]] 6 1))
  (check (string/find "#0!6@" run) "runs past three are counted")
  (def sgr |(term/color-sgr $0 $1 :truecolor))
  (check (deep= @[@[["▀" "38;2;255;0;0" "48;2;0;0;255"] ["▀" "38;2;0;255;0" "48;2;255;255;255"]]]
                (term/half-block-grid colors 2 2 sgr)))
  (check (deep= @[@[["▄" "38;2;0;0;255" :keep] nil]] (term/half-block-grid @[-1 -1 0xff -1] 2 2 sgr)))
  # 2 x 4: pixels 1 and 4 red, the rest blue: the octant after four the
  # block elements skip, red over blue.
  (def cell @[0xff0000 0xff 0xff 0xff0000 0xff 0xff 0xff 0xff])
  (check (deep= @[@[["\U01CD04" "38;2;255;0;0" "48;2;0;0;255"]]] (term/mosaic-grid cell 2 4 sgr [2 4])))
  (check (deep= @[@[["▀" "38;2;255;0;0" "48;2;0;0;255"]]]
                (term/mosaic-grid @[0xff0000 0xff0000 0xff0000 0xff0000 0xff 0xff 0xff 0xff] 2 4 sgr [2 4]))
         "the upper half block where it draws the mask")
  (check (deep= @[@[["\U01FB00" "38;2;255;0;0" "48;2;0;0;255"]]]
                (term/mosaic-grid @[0xff0000 0xff 0xff 0xff 0xff 0xff] 2 3 sgr [2 3]))
         "the first sextant")
  (check (= "\e[0;38;2;1;2;3m▀\e[0m \e[0m\n" (term/grid-text @[@[["▀" "38;2;1;2;3" :keep] nil]]))))

(deftest "inline images for a line-mode shell"
  (def png (fit/pixels-png (photo-pixels 64 48)))
  (def k (term/inline-image png :kitty 80 :cell [10 20]))
  (check (and k (string/has-prefix? "\e_Gf=100,s=64,v=48," k) (string/find "\e_Ga=p,i=" k) (string/has-suffix? "\e\\\n" k)) k)
  (def s (term/inline-image (fixture "photo.jpg") :sixel 80))
  (check (and s (string/has-prefix? "\eP0;1;0q\"1;1;24;16" s)) s)
  (def b (term/inline-image (fixture "photo.webp") :blocks 80 :profile :ansi256))
  (check (and b (string/find "\e[0;38;5;" b) (= 1 (length (util/lines (string/trimr b))))) "a 24x16 picture is one row of half blocks")
  (check (nil? (term/inline-image "not an image" :kitty 80)))
  (check (nil? (term/inline-image png nil 80)) "no protocol, no picture"))

# --- the clipboard's bitmap (sys/dib-pixels, native/ncsys.c) ----------------
# A Windows screenshot reaches the clipboard as a device-independent bitmap;
# its pixels are written as PNG (tui/composer.janet's clipboard-picture).

(defn- le [n v]
  (def b @"")
  (var x (if (< v 0) (+ v (math/pow 2 (* 8 n))) v))
  (for _ 0 n (buffer/push-byte b (mod x 256)) (set x (math/floor (/ x 256))))
  b)

(defn dib
  "A DIB of W x H at BPP bits: ROWS (top to bottom, each row's bytes before
  padding) after a HEADER-byte header (40, or 124 for a BITMAPV5HEADER),
  COMP, MASKS [r g b a] (in the V5 header, or after a 40-byte one),
  PALETTE bytes, TOP-DOWN as a negative height, REPEAT the masks after a
  V5 header as some writers do."
  [w h bpp rows &named header comp masks palette top-down repeat-masks]
  (default header 40)
  (default comp 0)
  (def stride (* 4 (div (+ (* w bpp) 31) 32)))
  (def b @"")
  (buffer/push b (le 4 header) (le 4 w) (le 4 (if top-down (- h) h)) (le 2 1) (le 2 bpp) (le 4 comp)
               (le 4 (* stride h)) (le 4 2835) (le 4 2835)
               (le 4 (if palette (div (length palette) 4) 0)) (le 4 0))
  (when (= header 124)
    (def [r g bl a] (or masks [0 0 0 0]))
    (buffer/push b (le 4 r) (le 4 g) (le 4 bl) (le 4 a) "BGRs")
    (buffer/push b (buffer/new-filled (- 124 60) 0)))
  (when (and masks (or (= header 40) repeat-masks))
    (each m (if (= comp 6) masks (take 3 masks)) (buffer/push b (le 4 m))))
  (when palette (buffer/push b palette))
  (def ordered (if top-down rows (reverse rows)))
  (each r ordered
    (buffer/push b r)
    (buffer/push b (buffer/new-filled (- stride (length r)) 0)))
  b)

(defn- px-bytes [px] (string (px :data)))

(defn- fails? [f] (try (do (f) false) ([_] true)))

(defn round-trips?
  "Whether PX written as PNG reads back as PX."
  [px]
  (def back (fit/png-pixels (fit/pixels-png px)))
  (and (= (px :width) (back :width)) (= (px :height) (back :height))
       (= (px :channels) (back :channels)) (= (string (px :data)) (string (back :data)))))

(deftest "a clipboard bitmap's pixels, every layout a screenshot comes in"
  # 24 bits, bottom-up, rows padded to four bytes (3 px = 9 bytes, 12 a row)
  (def b24 (dib 3 2 24 [(buffer "\x03\x02\x01" "\x06\x05\x04" "\x09\x08\x07")
                        (buffer "\x0c\x0b\x0a" "\x0f\x0e\x0d" "\x12\x11\x10")]))
  (def p24 (sys/dib-pixels b24))
  (check (= [3 2 3] [(p24 :width) (p24 :height) (p24 :channels)]) "RGB, its size")
  (check (= (string/from-bytes 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18) (px-bytes p24))
         "BGR turned RGB, the bottom-up rows put top first, the padding left out")
  (check (round-trips? p24) "written as PNG, read back the same")
  (check (deep= p24 (sys/dib-pixels (dib 3 2 24 [(buffer "\x03\x02\x01" "\x06\x05\x04" "\x09\x08\x07")
                                                (buffer "\x0c\x0b\x0a" "\x0f\x0e\x0d" "\x12\x11\x10")]
                                         :top-down true)))
         "a top-down bitmap reads the same")
  # 32 bits BI_RGB: the fourth byte zero everywhere is no alpha
  (def zero-alpha (sys/dib-pixels (dib 2 1 32 [(buffer "\x30\x20\x10\x00" "\x60\x50\x40\x00")] :top-down true)))
  (check (= 3 (zero-alpha :channels)) "all-zero alpha: opaque RGB")
  (check (= (string/from-bytes 0x10 0x20 0x30 0x40 0x50 0x60) (px-bytes zero-alpha)))
  (check (= 3 ((sys/dib-pixels (dib 1 1 32 [(buffer "\x01\x02\x03\xff")])) :channels)) "all-opaque alpha: RGB")
  (def alpha (sys/dib-pixels (dib 2 1 32 [(buffer "\x30\x20\x10\x80" "\x60\x50\x40\xff")])))
  (check (= 4 (alpha :channels)) "alpha that shows something: RGBA")
  (check (= (string/from-bytes 0x10 0x20 0x30 0x80 0x40 0x50 0x60 0xff) (px-bytes alpha)))
  (check (round-trips? alpha) "RGBA through PNG")
  # 32 bits BI_BITFIELDS after a 40-byte header, the channels in another order
  (def fields (sys/dib-pixels (dib 1 1 32 [(buffer "\x11\x22\x33\x00")] :comp 3
                                   :masks [0x000000FF 0x0000FF00 0x00FF0000 0])))
  (check (= (string/from-bytes 0x11 0x22 0x33) (px-bytes fields)) "the masks place each channel")
  # BITMAPV5HEADER with bit fields and an alpha mask, bottom-up
  (def v5-rows [(buffer "\x01\x02\x03\x40") (buffer "\x04\x05\x06\xff")])
  (def v5 (sys/dib-pixels (dib 1 2 32 v5-rows :header 124 :comp 3 :masks [0xFF0000 0xFF00 0xFF 0xFF000000])))
  (check (= 4 (v5 :channels)) "the V5 header's alpha mask")
  (check (= (string/from-bytes 3 2 1 0x40 6 5 4 0xff) (px-bytes v5)))
  (check (deep= v5 (sys/dib-pixels (dib 1 2 32 v5-rows :header 124 :comp 3 :repeat-masks true
                                        :masks [0xFF0000 0xFF00 0xFF 0xFF000000])))
         "masks repeated after a V5 header are stepped over")
  # 16 bits, BI_RGB's 5-5-5
  (def p16 (sys/dib-pixels (dib 2 1 16 [(buffer "\x00\x7c" "\x1f\x00")])))
  (check (= (string/from-bytes 255 0 0 0 0 255) (px-bytes p16)) "5-5-5 scaled to eight bits")
  # 8 and 1 bits through a palette
  (def pal (buffer "\x00\x00\xff\x00" "\x00\xff\x00\x00"))
  (check (= (string/from-bytes 255 0 0 0 255 0 255 0 0) (px-bytes (sys/dib-pixels (dib 3 1 8 [(buffer "\x00\x01\x00")] :palette pal))))
         "8 bits: palette indices")
  (check (= (string/from-bytes 0 255 0 255 0 0 0 255 0) (px-bytes (sys/dib-pixels (dib 3 1 1 [(buffer "\xa0")] :palette pal))))
         "1 bit: the high bit first")
  # what is not a bitmap read here
  (check (fails? (fn [] (sys/dib-pixels (string/slice b24 0 50)))) "rows cut off")
  (check (fails? (fn [] (sys/dib-pixels "short"))) "no header")
  (check (fails? (fn [] (sys/dib-pixels (dib 1 1 24 [(buffer "\x00\x00\x00")] :comp 1)))) "RLE is not read")
  (check (fails? (fn [] (sys/dib-pixels (dib 1 1 24 [] :top-down true)))) "no rows at all"))

(finish)
