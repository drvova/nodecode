#!/bin/sh
# build-windows.sh -- cross-compile nodecode.exe for x86_64 Windows on Linux.
#
#   tools/build-windows.sh            -> build/windows/nodecode.exe
#
# What it needs: mingw-w64 (x86_64-w64-mingw32-gcc), wine64 (to run the
# Windows janet that makes the image), git, curl, make, perl, unzip, and
# the Linux janet and jpm this port builds with (tools/build-runtime.sh).
# Debian/Ubuntu: apt-get install mingw-w64 wine64 wine64-preloader
#
# The steps, each kept in WORK and skipped when its output is there:
#   1. Janet at build-runtime.sh's pinned commit with ../patches applied, its
#      amalgamated janet.c compiled by mingw into janet.exe (exporting the C
#      API, so a native module DLL links against it) and libjanet.a. Built
#      with JANET_OS_NAME=windows: a mingw Janet otherwise says (os/which) is
#      :mingw, and the port, like Janet's MSVC build, reads :windows.
#   2. OpenSSL (OPENSSL_VERSION, its release tarball checked against the
#      sha256 pinned here), static, for the mingw64 target.
#   3. native/ncsys.c twice: ncsys.dll for the image step, and an object with
#      the static entry janet_module_entry_ncsys for the executable.
#   4. The image: tools/windows-image.janet run by janet.exe under wine from a
#      staging folder (nodecode/, cells/, build/ncsys.dll), so every
#      top-level form is evaluated on Windows. Then tools/windows-main.janet
#      wraps it in jpm's C, and mingw links nodecode.exe, static throughout:
#      it depends on Windows' own DLLs alone.
#   5. MinGit (MINGIT_VERSION, sha256 pinned here) for the tests under wine.
#
# Environment: WORK (default build/windows/work), JANET_REPO, JANET_COMMIT
# (as build-runtime.sh), OPENSSL_VERSION, OPENSSL_SHA256, MINGIT_VERSION,
# MINGIT_SHA256, CROSS (default
# x86_64-w64-mingw32-), WINE (default wine64 on PATH, else
# /usr/lib/wine/wine64), WINEPREFIX (default WORK/wineprefix), EXTRA_CFLAGS
# (added to Janet's and ncsys's compiles: -g for a debugger's build).
#
# SPDX-License-Identifier: MIT
set -eu
here=$(cd "$(dirname "$0")/.." && pwd)
out="$here/build/windows"
work=${WORK:-$out/work}
repo=${JANET_REPO:-https://github.com/janet-lang/janet.git}
commit=${JANET_COMMIT:-$(sed -n 's/^commit=\${JANET_COMMIT:-\([0-9a-f]*\)}.*/\1/p' "$here/tools/build-runtime.sh")}
ossl_version=${OPENSSL_VERSION:-3.5.10}
ossl_sha256=${OPENSSL_SHA256:-809c73022dfbda5dc7c6c6908cb838d59cbbace61c02f4e6b5cbf0b3c456ca03}
mingit_version=${MINGIT_VERSION:-2.47.1}
mingit_sha256=${MINGIT_SHA256:-7b26cc61866c5c0ec050797f57837bf064eacd3aaa87ae316e96c6936235cf29}
cross=${CROSS:-x86_64-w64-mingw32-}
cc="${cross}gcc"
jobs=$(getconf _NPROCESSORS_ONLN 2>/dev/null || echo 2)
wine=${WINE:-$(command -v wine64 || echo /usr/lib/wine/wine64)}
export WINEPREFIX=${WINEPREFIX:-$work/wineprefix}
# Wine 9 aborts at start ("free(): invalid pointer") with TMPDIR set; a
# missing Mono or Gecko is not asked for; Wine's own chatter is off.
export WINEDLLOVERRIDES="mscoree,mshtml="
export WINEDEBUG=${WINEDEBUG:--all}
mkdir -p "$work" "$out"

# --- 1. Janet ---------------------------------------------------------------
janet_src="$work/janet"
jw="$work/janet-windows"
if [ ! -f "$jw/janet.exe" ]; then
  if [ ! -d "$janet_src/.git" ]; then
    git init -q "$janet_src"
    git -C "$janet_src" remote add origin "$repo"
  fi
  git -C "$janet_src" fetch -q --depth 1 origin "$commit"
  git -C "$janet_src" checkout -q --force FETCH_HEAD
  for p in "$here"/patches/janet-*.patch; do
    git -C "$janet_src" apply --check "$p" 2>/dev/null && git -C "$janet_src" apply "$p" \
      || git -C "$janet_src" apply --reverse --check "$p"   # already applied
  done
  make -C "$janet_src" -j"$jobs" build/c/janet.c build/c/shell.c
  mkdir -p "$jw/include"
  jflags="-std=c99 -O2 ${EXTRA_CFLAGS:-} -DJANET_OS_NAME=windows -I$janet_src/src/include -I$janet_src/src/conf"
  "$cc" $jflags -c "$janet_src/build/c/janet.c" -o "$jw/janet.o"
  "$cc" $jflags -c "$janet_src/build/c/shell.c" -o "$jw/shell.o"
  "${cross}ar" rcs "$jw/libjanet.a" "$jw/janet.o"
  "$cc" -o "$jw/janet.exe" "$jw/janet.o" "$jw/shell.o" \
    -Wl,--out-implib,"$jw/libjanet-exe.a" -lws2_32 -lpsapi -lwsock32
  cp "$janet_src/src/include/janet.h" "$janet_src/src/conf/janetconf.h" "$jw/include/"
fi

# --- 2. OpenSSL -------------------------------------------------------------
ossl="$work/openssl"
if [ ! -f "$ossl/lib/libssl.a" ]; then
  tarball="$work/openssl-$ossl_version.tar.gz"
  [ -f "$tarball" ] || curl -fsSL -o "$tarball" \
    "https://github.com/openssl/openssl/releases/download/openssl-$ossl_version/openssl-$ossl_version.tar.gz"
  echo "$ossl_sha256  $tarball" | sha256sum -c -
  rm -rf "$work/openssl-src" && mkdir -p "$work/openssl-src"
  tar -xzf "$tarball" -C "$work/openssl-src"
  (cd "$work/openssl-src/openssl-$ossl_version" &&
   ./Configure mingw64 no-shared no-tests no-docs no-apps \
     --cross-compile-prefix="$cross" --prefix="$ossl" --libdir=lib &&
   # Configure would prefix a Windows --openssldir with the Unix --prefix (it
   # is not absolute to a Unix perl), so the Windows default is given to make.
   make -j"$jobs" OPENSSLDIR="C:/Program Files/Common Files/SSL" build_libs &&
   make install_dev)
fi

# --- 3. ncsys ---------------------------------------------------------------
winlibs="-lws2_32 -lcrypt32 -ladvapi32 -luser32 -lgdi32 -lshell32 -lbcrypt -lpsapi -lwsock32 -lole32 -loleaut32 -ltaskschd -lwindowscodecs -luuid"
nflags="-std=c99 -O2 ${EXTRA_CFLAGS:-} -Wall -I$jw/include -I$ossl/include"
stage="$work/stage"
mkdir -p "$stage/build"
"$cc" $nflags -DJANET_DLL_IMPORT -shared -o "$stage/build/ncsys.dll" "$here/native/ncsys.c" \
  "$jw/libjanet-exe.a" "$ossl/lib/libssl.a" "$ossl/lib/libcrypto.a" $winlibs
"$cc" $nflags -DJANET_ENTRY_NAME=janet_module_entry_ncsys -c "$here/native/ncsys.c" -o "$work/ncsys.o"

# --- 4. the image and the executable ----------------------------------------
# The version is worked out here, where git runs (nodecode/version.janet):
# the janet.exe under wine that makes the image has none to ask.
NODECODE_VERSION="${NODECODE_VERSION:-$(cd "$here" && janet -e '(import ./nodecode/version :as v) (prin v/version)')}"
export NODECODE_VERSION
echo "version: $NODECODE_VERSION"
for d in nodecode cells; do ln -sfn "$here/$d" "$stage/$d"; done
rm -f "$work/nodecode.jimage"
(cd "$stage" && unset TMPDIR TEMP TMP &&
 "$wine" "$jw/janet.exe" "$here/tools/windows-image.janet" nodecode/main.janet "$work/nodecode.jimage")
janet "$here/tools/windows-main.janet" "$work/nodecode.jimage" "$work/nodecode.c"
"$cc" -std=c99 -O2 -I"$jw/include" -c "$work/nodecode.c" -o "$work/nodecode.o"
# Its manifest (tools/windows/nodecode.manifest): long paths, asInvoker.
"${cross}windres" -I "$here/tools/windows" -O coff \
  -i "$here/tools/windows/nodecode.rc" -o "$work/nodecode.res.o"
"$cc" -o "$out/nodecode.exe" "$work/nodecode.o" "$work/ncsys.o" "$work/nodecode.res.o" "$jw/libjanet.a" \
  "$ossl/lib/libssl.a" "$ossl/lib/libcrypto.a" $winlibs -static
# The tests under wine (test/run-wine.janet) run from source with this
# janet.exe, which imports /build/ncsys as build/ncsys.dll, beside the
# Linux build's ncsys.so.
cp "$jw/janet.exe" "$out/janet.exe"
cp "$stage/build/ncsys.dll" "$here/build/ncsys.dll"

# --- 5. Git for Windows, for the tests --------------------------------------
# MinGit (busybox flavour), unpacked into WORK/mingit: test/run-wine.janet
# puts its git.exe and its busybox as sh.exe and bash.exe (full Git for
# Windows' bin\ has both) on the tests' Windows PATH, the Git for Windows a
# Windows install of nodecode asks for.  Not part of the executable.
mingit="$work/mingit"
if [ ! -f "$mingit/mingw64/bin/bash.exe" ]; then
  zip="$work/mingit-$mingit_version.zip"
  [ -f "$zip" ] || curl -fsSL -o "$zip" \
    "https://github.com/git-for-windows/git/releases/download/v$mingit_version.windows.1/MinGit-$mingit_version-busybox-64-bit.zip"
  echo "$mingit_sha256  $zip" | sha256sum -c -
  rm -rf "$mingit" && mkdir -p "$mingit"
  unzip -q "$zip" -d "$mingit"
  cp "$mingit/mingw64/bin/busybox.exe" "$mingit/mingw64/bin/sh.exe"
  cp "$mingit/mingw64/bin/busybox.exe" "$mingit/mingw64/bin/bash.exe"
fi
ls -l "$out/nodecode.exe"
