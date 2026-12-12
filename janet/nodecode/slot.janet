# slot.janet -- a module an eager one reaches only when it is called: in the
# built executable it rides the image packed (lazy.janet) and is unpacked the
# first time one of its exports is asked for; run from source, it is
# required then.
#
# SPDX-License-Identifier: MIT
#
# A slot is declared where its exports are wanted, before the seal, by the
# module path an `import` there would take (`(slot/declare "./jpeg" ['decode])`
# in image/fit.janet): loaded through the slot, the module lands in the
# module cache under the same name the import would give it.  Building the
# executable, lazy.janet packs every slot declared (lazy/pack-slots!).  This
# module imports nothing, so any module can declare one without an import
# cycle; what unpacks a pack is lazy.janet's, set into `state` when it loads.

(def state
  "What unpacks a slot's pack: :unpack, a function of the slot answering
  its exports, set by lazy.janet."
  @{:unpack nil})

(def slots "Every slot declared, in order." @[])

(defn declare
  "A slot for the module at PATH (as an `import` in the declaring module
  takes it) exporting SYMS: a table `resolve` reads."
  [path syms]
  (def s @{:path path :file (dyn :current-file) :syms syms})
  (array/push slots s)
  s)

(defn load-module
  "The environment of SLOT's module, required as the declaring module's own
  import would require it."
  [slot]
  (with-dyns [:current-file (slot :file)] (require (slot :path))))

(defn exports-of
  "The values ENV binds to SYMS, by symbol."
  [env syms]
  (tabseq [s :in syms
           :let [b (or (get env s) (error (string "the slotted module binds no " s)))]]
    s (if (b :ref) (get (b :ref) 0) (b :value))))

(defn resolve
  "The value SLOT's module binds to SYM: the pack unpacked, or the module
  required, the first time."
  [slot sym]
  (def exports
    (or (slot :exports)
        (let [e (if (slot :bytes)
                  ((state :unpack) slot)
                  (exports-of (load-module slot) (slot :syms)))]
          (put slot :exports e)
          (put slot :bytes nil)
          e)))
  (or (get exports sym) (error (string (slot :path) " exports no " sym))))

(defn loaded?
  "Whether SLOT's module has been unpacked or required."
  [slot]
  (truthy? (slot :exports)))

(defmacro stubs
  "Define, privately, PREFIX/SYM for each of SYMS: a function that calls
  SLOT's SYM with its arguments, so a module calls a slotted one as its
  import would have named it.  Each SYM must be a function of the slot."
  [slot prefix syms]
  ~(upscope
     ,;(seq [s :in syms]
         ~(defn- ,(symbol prefix "/" s) [& args] ((,resolve ,slot ',s) ;args)))))
