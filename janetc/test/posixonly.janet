# POSIX-only calls split from bindings2.janet: Janet rejects them on Windows. The chroot error
# text depends on the platform and privileges (ENOENT, EPERM), so only the failure is shown.
(pp (first (protect (os/posix-chroot "/nonexistent-g23"))))
(flush)
(def p (os/posix-fork))
(if p (pp (os/proc-wait p)) (os/exit 3))
