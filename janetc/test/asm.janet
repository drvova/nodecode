# asm assembles Janet bytecode; the result runs on janetc's bytecode interpreter.
(def fibasm (asm '{:arity 1
                   :bytecode [(ltim 1 0 0x2) (jmpif 1 :done) (lds 1) (addim 0 0 -0x1)
                              (push 0) (call 2 1) (addim 0 0 -0x1) (push 0) (call 0 1)
                              (add 0 0 2) :done (ret 0)]}))
(pp (map fibasm [0 1 10 20]))
(pp (disasm fibasm :bytecode))
(pp (disasm fibasm :slotcount))
# A disasm/asm round trip keeps a working function.
(pp ((asm (disasm fibasm)) 15))
# Closures capture the creating frame; upvalues read and write it.
(def adder (asm '{:arity 1
                  :bytecode [(clo 1 0) (ret 1)]
                  :defs [{:arity 1 :environments [-1]
                          :bytecode [(ldu 1 0 0) (add 1 1 0) (setu 1 0 0) (ret 1)]}]}))
(def acc (adder 10))
(pp [(acc 5) (acc 5)])
(pp (((asm (disasm adder)) 1) 2))
# Native functions as constants, varargs and data constructors.
(def f (asm ~{:arity 1 :vararg true :max-arity 100 :constants [,string]
              :bytecode [(ldc 2 0) (push 0) (pusha 1) (call 3 2)
                         (push2 3 0) (mktup 4) (ret 4)]}))
(pp (f :a :b "c"))
(pp (not (first (protect ((identity f)))))) # via identity: Janet rejects a known (f) at compile time
# Errors, signals and type checks.
(pp (protect ((asm '{:arity 1 :bytecode [(err 0)]}) "boom")))
(def y (asm (quote {:arity 1 :bytecode [(ldi 0 7) (sig 1 0 3) (ret 1)]})))
(def fb (fiber/new y :y))
(pp [(resume fb) (resume fb :back) (fiber/status fb)])
(pp (protect ((asm '{:arity 1 :bytecode [(tchck 0 (:number :nil)) (ret 0)]}) "s")))
# The optimizer folds constants and compacts slots.
(pp (disasm (asm ~{:bytecode [(ldi 0 10) (movn 1 0) (add 2 0 1) (add 3 1 1)
                              (add 4 0 0) (add 5 2 3) (ret 5)] :slotcount 40} :o) :bytecode))
# Assembly is verified.
(pp (protect (asm '{:arity 0 :bytecode [(ldi 0 1)]})))
(pp (protect (asm '{:arity 0 :bytecode [(ret 0)] :symbolmap [[1 2 3]]})))
(pp (protect (asm '{:arity 0 :bytecode [(foo 0)]})))
