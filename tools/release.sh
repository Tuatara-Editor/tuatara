#!/usr/bin/env bash
# tools/release.sh --- Put together Tuatara as it is given to others.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# Put together build/release/tuatara/, Tuatara as it is given to others: the
# program and what it reads beside it, so that the directory runs wherever it
# is copied, nothing compiled there: grammars/ (the grammars, and
# tuatara-syntax-helper, the program with tree-sitter in it that runs them),
# terminal/ (the terminal library, its layout, Ghostty's licence and in
# terminal/licenses/ those of what the library compiles in), syntax/ (the
# grammars' rules), source/ (the Lisp sources, which help links to), icons/,
# the licence and the README; grammars/licenses/ holds each grammar's licence
# (tools/grammars.sh), man/ the manual pages (tuatara.1, tuatara-init.5),
# licenses/ those of SBCL and of the Lisp libraries the program carries.
# Beside it, build/release/tuatara-sources.tar.zst holds what the release is
# made from, to go with it wherever it is given: Tuatara at the last commit,
# the Lisp libraries as Quicklisp gave them, Ghostty at the commit of
# lisp/terminal/library.pin, and tree-sitter and every grammar at the commit
# of syntax/grammars.tsv, each repository without its history.
# The program is built from the last commit, put with a Quicklisp of its own
# (tools/lisp-archives.sh install: the pinned client and the listed
# libraries, nothing of this machine's Quicklisp; the downloads are kept in
# build/lisp-downloads/) into a new directory,
# /tmp/tuatara-release-build.XXXXXX/, so that the places of its sources it
# keeps are that directory's; it is refused when it still names this
# machine's home directory or user, as is the release when any file of it
# does. The grammars and the terminal library are built here first and
# copied there, never compiled again; as they are built from the working
# tree, it stops when syntax/, lisp/terminal/ or tools/ differ from the last
# commit. Everything else it carries is the last commit's. build/tuatara, the program of this
# checkout, is left as it is. tools/appimage.sh and tools/distro-packages.sh
# make their packages of the release.
# Usage: tools/release.sh  (does nothing when the release is up to date)
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$root"
. tools/inside.sh
. tools/fetch.sh
# the grammars and the terminal library are built from the working tree:
# what they are built from must be the last commit's, untracked files too
if [ -n "$(git status --porcelain -- syntax lisp/terminal tools)" ]; then
  echo "tools/release.sh: syntax/, lisp/terminal/ or tools/ differ from the last commit, and the grammars and the" \
       "terminal library are built from them: commit or set aside the changes first" >&2
  git status --short -- syntax lisp/terminal tools >&2
  exit 1
fi
if [ -n "$(git status --porcelain --untracked-files=no)" ]; then
  echo "tools/release.sh: changes not committed are left out of the release" >&2
fi
tools/grammars.sh
tools/terminal-library.sh
# nothing to do when the release there was made from this commit, nothing
# changed since it, with these scripts, the same grammars and terminal
# library, the same Lisp libraries and the same SBCL
stamp="$root/build/release/.built-from"
wanted="$(git rev-parse HEAD) $(stamp_of tools/release.sh tools/lisp-archives.sh tools/lisp-archives.sha256 \
            tools/build-image.lisp tools/build-image.sh tools/inside.sh tools/fetch.sh tools/licence-names.sh \
            build/grammars/.built-from build/terminal/.built-from)"
if [ -z "$(git status --porcelain --untracked-files=no)" ] &&
   [ -f "$stamp" ] && [ "$(cat "$stamp")" = "$wanted" ] && [ -x build/release/tuatara/tuatara ] &&
   [ -f build/release/tuatara-sources.tar.zst ]; then
  echo "$root/build/release/tuatara"
  exit 0
fi
rm -f "$stamp"
# a new directory of this account's alone, which the toolbox sees at the same path;
# it and the directory the sources are packed in go however the script ends
work="$(mktemp -d /tmp/tuatara-release-build.XXXXXX)"
pack=""
trap 'rm -rf "$work" ${pack:+"$pack"}' EXIT
mkdir -p "$work/src/build" "$work/cache"
git archive HEAD | tar -x -C "$work/src"
cp -a build/grammars build/terminal "$work/src/build/"
tools/lisp-archives.sh install "$work/quicklisp" "$root/build/lisp-downloads"
"$work/src/tools/build-image.sh" \
  QUICKLISP_SETUP="$work/quicklisp/setup.lisp" XDG_CACHE_HOME="$work/cache" \
  CL_SOURCE_REGISTRY="(:source-registry (:tree \"$work/src/\") :ignore-inherited-configuration)" \
  TUATARA_BUILD="$(git rev-parse --short=7 HEAD) nil $(date +%F)"
program="$work/src/build/tuatara"
if names_this_machine "$program"; then
  echo "tools/release.sh: $program names this machine's home directory or user, where shown above: not released" >&2
  exit 1
fi
out="$root/build/release/tuatara"
rm -rf "$out"
mkdir -p "$out/grammars" "$out/terminal" "$out/syntax"
cp "$program" "$out/"
# the Lisp sources stand beside the program, for help's links to where a name is defined
mkdir -p "$out/source"
git archive HEAD lisp src frontends | tar -x -C "$out/source"
# the sources go with the release (tuatara-sources.tar.zst, put together below)
pack="$(mktemp -d)"
top="$pack/tuatara-sources"
mkdir -p "$top/grammars" "$top/lisp"
# the licence of every Lisp system the program carries (tools/build-image.lisp
# lists them), from its sources, else from data/licenses/ for one SBCL carries
# compiled; the sources of each that is neither Tuatara nor part of SBCL
mkdir -p "$out/licenses/lisp" "$out/licenses/sbcl"
# beside the SBCL that built it: a system's package (share/licenses/) or SBCL's own installer (share/doc/)
inside sh -c 'top="$(dirname "$(command -v sbcl)")/.."
  for file in "$top/share/licenses/sbcl/COPYING" "$top/share/doc/sbcl/COPYING"; do
    [ -f "$file" ] && exec cat "$file"
  done' > "$out/licenses/sbcl/COPYING" || true
[ -s "$out/licenses/sbcl/COPYING" ] || { echo "tools/release.sh: SBCL's licence (COPYING) is not found" >&2; exit 1; }
unlicensed=""
while IFS=$'\t' read -r name directory; do
  case "$name" in
    tuatara|sb-*) continue ;;  # Tuatara's own, and SBCL's under its licence
    asdf|uiop|asdf-package-system) text=asdf ;;
    *) text="$name" ;;
  esac
  kept="$out/licenses/lisp/$text"
  if [ ! -d "$kept" ]; then
    found=""
    if [ -n "$directory" ]; then
      found="$(bash tools/licence-names.sh --files "$directory")"
    fi
    if [ -n "$found" ]; then
      mkdir -p "$kept"
      while IFS= read -r file; do cp "$file" "$kept/"; done <<< "$found"
    elif [ -f "data/licenses/$text.txt" ]; then
      mkdir -p "$kept"; cp "data/licenses/$text.txt" "$kept/LICENSE"
    else
      unlicensed="$unlicensed $name"
    fi
  fi
  if [ -n "$directory" ]; then
    mkdir -p "$top/lisp/$name"
    tar -C "$directory" --exclude=.git -cf - . | tar -x -C "$top/lisp/$name"
  fi
done < "$work/src/build/lisp-systems.tsv"
if [ -n "$unlicensed" ]; then
  echo "tools/release.sh: no licence for the Lisp systems:$unlicensed. Its text goes in data/licenses/NAME.txt." >&2
  exit 1
fi
cp build/grammars/*.so build/grammars/tuatara-syntax-helper "$out/grammars/"
cp -r build/grammars/licenses "$out/grammars/licenses"
cp build/terminal/libghostty-vt.so build/terminal/libtuatara-terminal.so build/terminal/layout.sexp \
   build/terminal/LICENSE-ghostty "$out/terminal/"
cp -r build/terminal/licenses "$out/terminal/licenses"
# their debugging information names the directories they were built in
strip --strip-debug "$out/terminal/libghostty-vt.so" "$out/terminal/libtuatara-terminal.so" \
      "$out/grammars/tuatara-syntax-helper"
# what is copied from the sources is the last commit's, as the program is
for kind in rules indents textobjects injections locals tags; do
  cp -r "$work/src/syntax/$kind" "$out/syntax/$kind"
done
# each grammar's repository, commit and licence
cp "$work/src/syntax/grammars.tsv" "$out/syntax/"
cp -r "$work/src/data/icons" "$out/icons"
# tuatara(1) and tuatara-init(5), made by the program just built (tools/build-image.lisp)
cp -r "$work/src/build/man" "$out/man"
# the completion of the options for bash, made by the same program
cp -r "$work/src/build/completion" "$out/completion"
cp "$work/src/LICENSE" "$work/src/README.org" "$work/src/TRADEMARKS.md" "$out/"
# nothing given to others names this machine, the program checked above
mapfile -d '' -t given < <(find "$out" -type f ! -path "$out/tuatara" -print0)
if names_this_machine "${given[@]}"; then
  echo "tools/release.sh: files of $out name this machine's home directory or user, where shown above: not released" >&2
  exit 1
fi
rm -rf "$work"

. tools/grammar-build.sh
# the rest of the sources, each grammar exactly at its pinned commit (the
# patches of syntax/patches/ go with Tuatara's sources, applied as the build
# does); a grammar a grammar requires lives in its node_modules/
git archive --prefix=tuatara-sources/tuatara/ HEAD | tar -x -C "$pack"
if [ "$(https_git -C build/terminal-sources rev-parse -q --verify HEAD)" != \
     "$(awk -F'\t' '$1 == "commit" { print $2 }' lisp/terminal/library.pin)" ] ||
   [ -n "$(https_git -C build/terminal-sources status --porcelain)" ]; then
  echo "tools/release.sh: build/terminal-sources is not Ghostty as lisp/terminal/library.pin pins it, unchanged:" \
       "remove it and run tools/terminal-library.sh" >&2
  exit 1
fi
https_git -C build/terminal-sources archive --prefix=tuatara-sources/ghostty/ HEAD | tar -x -C "$pack"
while IFS=$'\t' read -r name url commit licence subpath; do
  [ "$name" = tree-sitter-cli ] && continue
  mkdir -p "$top/grammars/$name"
  if [ "$(https_git -C "build/grammar-sources/$name" rev-parse -q --verify "HEAD^{commit}")" != \
       "$(https_git -C "build/grammar-sources/$name" rev-parse -q --verify "$commit^{commit}")" ]; then
    echo "tools/release.sh: build/grammar-sources/$name is not at the commit syntax/grammars.tsv pins:" \
         "run tools/grammars.sh" >&2
    exit 1
  fi
  https_git -C "build/grammar-sources/$name" archive HEAD | tar -x -C "$top/grammars/$name"
done < <(grammar_manifest)
cat > "$top/README" <<EOF
The sources of Tuatara $(tuatara_version .) ($(git rev-parse --short=7 HEAD)) and of what its
release is built with: tuatara/ (GPL-3.0-or-later), lisp/ (the Lisp
libraries compiled into the program, each under the licence in its
directory), ghostty/ (the terminal library, MIT, with simdutf in its pkg/;
Highway, Wuffs and uucode, which it compiles in too, are fetched by its
build.zig.zon and are not in it, their licences in the release's
terminal/licenses/), and grammars/, tree-sitter and each grammar at the
commit tuatara/syntax/grammars.tsv names, under the licence it names there,
which the build patches as tuatara/syntax/patches/ says. tuatara/HACKING.org
says how to build it.
EOF
# the sources are given to others too: nothing in them names this machine. The
# terminal library and the grammars are archives of the commits they are pinned
# at, the same on every machine, so a path they name is their authors' own (a
# CI runner's home among them) and is let be.
mapfile -d '' -t given < <(find "$pack" -type f ! -path "$top/ghostty/*" ! -path "$top/grammars/*" -print0)
if names_this_machine "${given[@]}"; then
  echo "tools/release.sh: files of the sources name this machine's home directory or user, where shown above:" \
       "not released" >&2
  exit 1
fi
tar -C "$pack" -cf - tuatara-sources | zstd -19 -T0 -q -f -o "$root/build/release/tuatara-sources.tar.zst"
echo "$wanted" > "$stamp"
echo "$out"
