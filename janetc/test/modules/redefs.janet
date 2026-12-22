# defines core names, and uses macex and eval
(defn uses [x xs] [(when x :core) (count odd? xs) (when-let [y x] y)])
(defn expand [form] (macex form))
(defmacro when :shadow [& xs] ~[:mine ,;xs])
(defn count [& xs] :mine)
(defn odd? [& xs] :mine)
(defmacro if-let :shadow [& xs] :mine)
