(defn main [prog & args]
  (print prog " " (string/join args "+"))
  (when (= (first args) "fail") (error (string "failed with " (length args))))
  (os/exit (length args)))
