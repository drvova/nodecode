# flycheck compiles a file without running it, but for its imports and definitions of macros.
(flycheck "../modules/ends/checked.janet") (flycheck "nofile.janet") (print (dyn :flychecking))
