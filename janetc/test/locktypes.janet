# ev/lock and ev/rwlock are different types.
(each f [ev/acquire-lock ev/release-lock ev/acquire-rlock ev/release-rlock ev/acquire-wlock ev/release-wlock] (pp (protect (f 1))) (pp ((protect (f (ev/lock))) 0)) (pp ((protect (f (ev/rwlock))) 0)))
(pp (protect (string/replace-all "0x" "" (string/slice (string (ev/rwlock)) 0 14))))
(pp (map type [(ev/lock) (ev/rwlock)]))
