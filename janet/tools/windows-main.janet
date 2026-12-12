# windows-main.janet -- the C source of nodecode.exe around its image.
#
# SPDX-License-Identifier: MIT
#
#   janet tools/windows-main.janet IMAGE OUT.c
#
# Run on the build machine by tools/build-windows.sh, after
# tools/windows-image.janet marshalled IMAGE under the Windows janet. The C is
# jpm's own (create-buffer-c-impl and make-bin-source, as `jpm build` writes
# it for an executable), with the native module ncsys registered statically
# under the prefix the image names its functions by.

(import jpm/cc)

(def [_ image out] (dyn :args))
(cc/create-buffer-c-impl (slurp image) out "janet_payload_image")
(spit out
      (cc/make-bin-source
        "extern void janet_module_entry_ncsys(JanetTable *);\n"
        (string "    temptab = janet_table(0);\n"
                "    temptab->proto = env;\n"
                "    janet_module_entry_ncsys(temptab);\n"
                "    janet_env_lookup_into(lookup, temptab, \"ncsys/\", 0);\n\n")
        false)
      :ab)
