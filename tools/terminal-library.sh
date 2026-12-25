#!/usr/bin/env bash
# tools/terminal-library.sh --- Build the terminal library M-x terminal draws with.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# The library is libghostty-vt, built from Ghostty at the commit
# lisp/terminal/library.pin names, with the patches of lisp/terminal/patches/
# applied in the order of their names, with the Zig the pin names, into
# build/terminal/ (libghostty-vt.so and its C headers). A patched library adds
# +patched to the version it says; a patch that does not apply stops the build,
# and the sources are put back to their commit after it. It is optimised, and
# for glibc 2.28 and later, so that the same file runs on older systems too.
# Beside it go layout.sexp, what its headers say of the enumerations and
# structures the emulator reads (lisp/terminal/layout.c, run with the C
# compiler), and libtuatara-terminal.so
# (lisp/terminal/shim.c, built by Zig for TARGET too); a release carries it in
# terminal/ beside the program, built for each processor (TARGET, this
# machine's processor with glibc 2.28, as x86_64-linux-gnu.2.28 or
# aarch64-linux-gnu.2.28, unless given), so no one compiles it but us. Beside
# Ghostty's licence (LICENSE-ghostty), those of what the library compiles in go
# in build/terminal/licenses/: simdutf's, Highway's, Wuffs's, uucode's (with
# those of the Unicode data and the UTF-8 decoder it carries) and Zig's (its
# standard library and the C++ library it compiles in), each in a directory of
# its name, licenses.tsv naming each and its licence as an SPDX expression that
# joins others by AND; the build stops when one cannot be found.
# Nothing is fetched or compiled while Tuatara runs.
# Usage: tools/terminal-library.sh [TARGET]  (does nothing when it is up to date)
#        tools/terminal-library.sh --stamp [TARGET]  (says what an up-to-date build records)
set -euo pipefail
say_stamp=""
if [ "${1:-}" = --stamp ]; then say_stamp=1; shift; fi
root="$(cd "$(dirname "$0")/.." && pwd)"
. "$root/tools/fetch.sh"
pin="$root/lisp/terminal/library.pin"
native="$(uname -m)-linux-gnu.2.28"
target="${1:-$native}"
field() { awk -F'\t' -v k="$1" '$1 == k { print $2 }' "$pin"; }
repository="$(field repository)" commit="$(field commit)" zig_wanted="$(field zig)" version="$(field version)"
out="$root/build/terminal"
[ "$target" = "$native" ] || out="$root/build/terminal-$target"
sources="$root/build/terminal-sources"
stamp="$out/.built-from"
shopt -s nullglob
patches=("$root"/lisp/terminal/patches/*.patch)
shopt -u nullglob
# Raise it when the steps below change what is built; rewording this file does not call for a build.
recipe=1
wanted="$( (cat "$pin" "$root/lisp/terminal/layout.c" "$root/lisp/terminal/shim.c" ${patches[@]+"${patches[@]}"}
           echo "recipe $recipe") |
  sha256sum | cut -c1-16)-$target"
if [ -n "$say_stamp" ]; then echo "$wanted"; exit 0; fi
# the layout program below is built and run here, so a target of another processor cannot be built
if [ "${target%%-*}" != "$(uname -m)" ]; then
  echo "tools/terminal-library.sh: $target is for another processor than this machine's ($(uname -m))." >&2
  exit 1
fi
# up to date when built from these inputs with every file a release takes from it there
built() {
  local file
  for file in libghostty-vt.so libtuatara-terminal.so layout.sexp LICENSE-ghostty licenses/licenses.tsv; do
    [ -f "$out/$file" ] || return 1
  done
}
if [ -f "$stamp" ] && [ "$(cat "$stamp")" = "$wanted" ] && built; then exit 0; fi
if ! command -v zig >/dev/null || [ "$(zig version)" != "$zig_wanted" ]; then
  echo "tools/terminal-library.sh: Zig $zig_wanted is needed to build the terminal library" \
       "(have: $(zig version 2>/dev/null || echo none)); HACKING.org says where to get it" >&2
  exit 1
fi
# a build stopped part way is never taken for a whole one
rm -f "$stamp"
fetch_commit "$sources" "$repository" "$commit"
# the sources as the commit holds them, but for what Zig keeps between builds
pristine() { pristine_checkout "$sources" .zig-cache zig-pkg; }
pristine
trap pristine EXIT
for patch in ${patches[@]+"${patches[@]}"}; do
  if ! https_git -C "$sources" apply "$patch"; then
    echo "tools/terminal-library.sh: lisp/terminal/patches/${patch##*/} does not apply to Ghostty at $commit:" \
         "not built. It says when it may go." >&2
    exit 1
  fi
done
rm -rf "$out.new"
(cd "$sources" && zig build -Demit-lib-vt -Dlib-version-string="$version${patches:++patched}" -Doptimize=ReleaseSafe \
  -Dtarget="$target" --prefix "$out.new" >/dev/null)
# the licences of what the library compiles in, each in licenses/NAME/
licences="$out.new/licenses"
mkdir -p "$licences"
zig_env="$(zig env)"
zig_cache="$(sed -n 's/^ *\.global_cache_dir = "\(.*\)",$/\1/p' <<<"$zig_env")"
zig_lib="$(sed -n 's/^ *\.lib_dir = "\(.*\)",$/\1/p' <<<"$zig_env")"
missing() { echo "tools/terminal-library.sh: no licence for $1 ($2): not built" >&2; exit 1; }
# the hash Ghostty's build.zig.zon file $1 gives its dependency $2
zon_hash() {
  awk -v name=".$2 = .{" '
    index($0, name) { found = 1 }
    found && /\.hash = "/ { sub(/.*\.hash = "/, ""); sub(/".*/, ""); print; exit }' "$sources/$1"
}
# file $3 of the package of Zig's cache with the hash $2, as a licence of $1
from_package() {
  local dir="$zig_cache/p/$2"
  mkdir -p "$licences/$1"
  if [ -d "$dir" ]; then
    cp "$dir/$3" "$licences/$1/" 2>/dev/null || missing "$1" "$3"
  else
    tar -xzOf "$dir.tar.gz" "$2/$3" > "$licences/$1/$(basename "$3")" 2>/dev/null || missing "$1" "$3"
  fi
}
# the file at $3, which must have the SHA-256 $4, as licence $2 of $1: fetched
# once and kept in build/licence-cache/ by its SHA-256, so that the library
# builds again without the network
cache="$root/build/licence-cache"
from_address() {
  mkdir -p "$licences/$1" "$cache"
  checked_download "$3" "$cache/$4" "$4" || missing "$1" "$3"
  cp "$cache/$4" "$licences/$1/$2"
}
# simdutf, copied into Ghostty's sources: its licences at its version, and the
# notice of the part of it taken from PyTorch, from its own text
simdutf_version=9.0.0
simdutf_h="$sources/pkg/simdutf/vendor/simdutf.h"
grep -q "^#define SIMDUTF_VERSION \"$simdutf_version\"" "$simdutf_h" ||
  missing simdutf "simdutf.h is not version $simdutf_version"
simdutf_licences="https://raw.githubusercontent.com/simdutf/simdutf/v$simdutf_version"
from_address simdutf LICENSE-MIT "$simdutf_licences/LICENSE-MIT" \
  fc8dbc04e03ad4efc08a647ffe7f995b811a95bc04c0e85a56d5277c6593fa5f
from_address simdutf LICENSE-APACHE "$simdutf_licences/LICENSE-APACHE" \
  3d34610fc6b5e1b0bfe4e2f36171c2d62c28ef05cb8d704f5a0073be41a43b3d
awk '/begin file include\/simdutf\/internal\/isadetection.h/ { on = 1; next } on && /^\/\* From/ { keep = 1 }
     keep { print } keep && /\*\// { exit }' "$simdutf_h" > "$licences/simdutf/NOTICE-isadetection"
grep -q "Redistribution and use" "$licences/simdutf/NOTICE-isadetection" || missing simdutf "the notice in simdutf.h"
from_package highway "$(zon_hash pkg/highway/build.zig.zon highway)" LICENSE
from_package highway "$(zon_hash pkg/highway/build.zig.zon highway)" LICENSE-BSD3
for file in LICENSE LICENSE-APACHE LICENSE-MIT; do
  from_package wuffs "$(zon_hash pkg/wuffs/build.zig.zon wuffs)" "$file"
done
from_package uucode "$(zon_hash build.zig.zon uucode)" LICENSE.md
# the licences uucode's own names, which its package leaves out
uucode_commit=1fb73433bba5d93366c57f23ff2e9d7939746500
grep -q "uucode-$uucode_commit\.tar\.gz" "$sources/build.zig.zon" ||
  missing uucode "build.zig.zon names no uucode $uucode_commit"
uucode_licences="https://raw.githubusercontent.com/jacobsandlund/uucode/$uucode_commit/licenses"
from_address uucode LICENSE_unicode "$uucode_licences/LICENSE_unicode" \
  1eda5a3b026870c737b22e8bcd4954338612c790db688242e003f41a4fa95175
from_address uucode LICENSE_Bjoern_Hoehrmann "$uucode_licences/LICENSE_Bjoern_Hoehrmann" \
  de219cece932aad5a817bf763393d8d149d378a15d2ad5320e3331eac07626dd
# Zig's own licence: beside its lib directory as ziglang.org gives it, or where a
# distribution puts it
mkdir -p "$licences/zig"
zig_licence=""
for file in "$zig_lib/../LICENSE" "$zig_lib/LICENSE" /usr/share/licenses/zig/LICENSE /usr/share/licenses/zig*/LICENSE* \
            /usr/share/doc/zig/LICENSE /usr/share/doc/zig*/LICENSE*; do
  if [ -f "$file" ]; then zig_licence="$file"; break; fi
done
[ -n "$zig_licence" ] || missing zig "LICENSE, beside $zig_lib or in /usr/share/licenses/zig/"
cp "$zig_licence" "$licences/zig/LICENSE"
cp "$zig_lib/libcxx/LICENSE.TXT" "$licences/zig/LICENSE-libcxx.TXT" 2>/dev/null || missing zig libcxx/LICENSE.TXT
printf '%s\t%s\n' \
  simdutf "(Apache-2.0 OR MIT) AND BSD-3-Clause" \
  highway "(Apache-2.0 OR BSD-3-Clause)" \
  wuffs "MIT AND Apache-2.0" \
  uucode "MIT AND Unicode-3.0" \
  zig "MIT AND Apache-2.0 WITH LLVM-exception" > "$licences/licenses.tsv"
# the library and its headers in place only now that every licence is there
mkdir -p "$out"
cp "$out.new/lib/libghostty-vt.so.$version" "$out/libghostty-vt.so"
rm -rf "$out/include"; cp -r "$out.new/include" "$out/include"
cp "$sources/LICENSE" "$out/LICENSE-ghostty"
rm -rf "$out/licenses"; cp -r "$licences" "$out/licenses"
zig cc -o "$out.new/layout" -I"$out/include" "$root/lisp/terminal/layout.c"
"$out.new/layout" > "$out/layout.sexp"
# what the library takes in a way Lisp cannot pass (lisp/terminal/shim.c),
# beside it: its calls into the library found when it is loaded, after the
# library
zig cc -target "$target" -O2 -fPIC -shared -o "$out/libtuatara-terminal.so" -I"$out/include" \
  "$root/lisp/terminal/shim.c"
rm -rf "$out.new"
echo "$wanted" > "$stamp"
