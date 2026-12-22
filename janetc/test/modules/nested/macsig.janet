(defmacro s [x] (signal :user0 "sig") nil)
(s 4)
