(print "start")
(defn deprec {:deprecated true} [x] x) (deprec 1)(defn dd {:deprecated :strict} [x] x) (dd 1)
(defn ww {:deprecated :normal} [x] x) (ww 1)