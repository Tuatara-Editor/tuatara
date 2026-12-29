# tools/grammar-build.sh --- How a tree-sitter grammar is generated, compiled and known by what it compiles: sourced by
# tools/grammars.sh, tools/grammars-inside.sh, tools/fuzz-grammars-inside.sh, tools/fuzz-helper-inside.sh and
# tools/release.sh.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
#
# The copies of the array.h of tree-sitter in many grammars read one struct
# type as another, which GCC compiles wrongly unless told not to assume that
# never happens. The assertions of a grammar are left out, as a failed one
# would end the helper program. Its character classes answer for any code point
# (syntax/safe-ctype.h), and the memory its scanner takes is counted with
# tree-sitter's, so that a parse's budget sees it (syntax/counted-memory.h).
# A scanner written in C++ (the YAML and Vue grammars have one) is compiled
# apart, with the same care but for the character classes and the memory:
# the headers of C++ take those back, and such scanners ask the wide ones
# (iswspace), which answer for any code point; its names are kept inside the
# grammar, as the same ones (Scanner::scan) are in several.
grammar_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
. "$grammar_root/tools/fetch.sh"
grammar_cflags=(-O2 -fPIC -shared -std=c11 -fno-strict-aliasing -DNDEBUG -include "$grammar_root/syntax/safe-ctype.h"
                -include "$grammar_root/syntax/counted-memory.h")
grammar_cxxflags=(-O2 -fPIC -fno-strict-aliasing -DNDEBUG -fvisibility=hidden)

# sanitize_flags: what fuzzing compiles with in place of the optimisation, and
# the assertions kept: the code is read by the address and undefined-behaviour
# sanitizers, and the first fault ends the run. grammar_sanitize_flags: the
# same for a grammar, but an empty copy from no memory (memcpy of 0 octets
# from NULL) and a number stored unaligned are left unreported: x86-64 does
# both safely, and many scanners do them, which would end the run before
# anything else is found.
sanitize_flags=(-g -O1 -fno-omit-frame-pointer -fsanitize=address,undefined -fno-sanitize-recover=undefined)
grammar_sanitize_flags=("${sanitize_flags[@]}" -fno-sanitize=nonnull-attribute,alignment)

# mode_flags MODE FLAG...: the FLAGs, one to a line, as compile_grammar's MODE (--assertions, --sanitize or
# none) wants them: -DNDEBUG dropped in the first two, and -O2 put in place of the sanitizer flags in the second
mode_flags() {
  local mode="$1" flag
  shift
  for flag in "$@"; do
    case "$mode:$flag" in
      --assertions:-DNDEBUG|--sanitize:-DNDEBUG) ;;
      --sanitize:-O2) printf '%s\n' "${grammar_sanitize_flags[@]}" ;;
      *) printf '%s\n' "$flag" ;;
    esac
  done
}

# compile_grammar SRC LIB [--assertions|--sanitize]: compile the grammar whose
# parser.c (and scanner.c or scanner.cc) are in the directory SRC into the
# shared library LIB; with --assertions, its assertions are kept, and with
# --sanitize they are kept and the sanitizers watch the code, as fuzzing wants
compile_grammar() {
  local src="$1" lib="$2" mode="${3:-}" cflags=() cxxflags=() link=()
  mapfile -t cflags < <(mode_flags "$mode" "${grammar_cflags[@]}")
  mapfile -t cxxflags < <(mode_flags "$mode" "${grammar_cxxflags[@]}")
  [ "$mode" = --sanitize ] && link=(-fsanitize=address,undefined)
  if [ -f "$src/scanner.cc" ]; then
    cc "${cflags[@]}" -I"$src" -c "$src/parser.c" -o "$lib.parser.o"
    c++ "${cxxflags[@]}" -I"$src" -c "$src/scanner.cc" -o "$lib.scanner.o"
    c++ -shared ${link[@]+"${link[@]}"} "$lib.parser.o" "$lib.scanner.o" -o "$lib"
    rm -f "$lib.parser.o" "$lib.scanner.o"
  else
    local files=("$src/parser.c")
    [ -f "$src/scanner.c" ] && files+=("$src/scanner.c")
    cc "${cflags[@]}" -I"$src" "${files[@]}" -o "$lib"
  fi
}

# compile_helper ROOT TREE_SITTER OUT [FLAGS...]: compile the program that runs the grammars for the editor
# (syntax/syntax.c and syntax/helper.c of the checkout ROOT, with the tree-sitter sources in the directory
# TREE_SITTER) into the file OUT, with the compiler FLAGS given
compile_helper() {
  local root="$1" tree_sitter="$2" out="$3"
  shift 3
  cc "$@" -std=c11 -D_POSIX_C_SOURCE=200112L -D_DEFAULT_SOURCE \
     -I"$tree_sitter/lib/include" -I"$tree_sitter/lib/src" \
     "$tree_sitter/lib/src/lib.c" "$root/syntax/syntax.c" "$root/syntax/helper.c" \
     -rdynamic -lpthread -ldl -o "$out"
}

# grammar_manifest: the rows of syntax/grammars.tsv (tab-separated NAME URL
# COMMIT LICENCE [SUBPATH]), without comments and blank lines
grammar_manifest() {
  grep -v '^#' "$grammar_root/syntax/grammars.tsv" | grep -v '^[[:space:]]*$'
}

# checked_cli URL SHA256 CLI: make CLI the tree-sitter program, unpacked each time from its archive CLI.gz, which is
# downloaded from URL unless it is there with SHA-256 SHA256, so that what is run is always what was checked; CLI.sha256
# is made to say SHA256, by which a grammar's stamp knows the program (grammar_stamp). False when the archive is not to
# be had as it was checked, or not to be unpacked: CLI is then as it was.
checked_cli() {
  local url="$1" sha256="$2" cli="$3"
  checked_download "$url" "$cli.gz" "$sha256" &&
    gunzip -c "$cli.gz" > "$cli.new" && chmod +x "$cli.new" && mv -f "$cli.new" "$cli" &&
    echo "$sha256" > "$cli.sha256"
}

# grammar_mirror URL: the project's repository of copies of the grammars that
# live elsewhere than on GitHub, for a grammar at URL, or nothing for one on
# GitHub. It is asked before URL, which may not answer; it adds what is new by
# itself once a week, and only the commit the manifest pins is ever taken.
grammar_mirror() {
  case "$1" in
    https://github.com/*) ;;
    *) echo https://github.com/Tuatara-Editor/tuatara-grammar-mirror ;;
  esac
}

# grammar_listed NAME: true when NAME is a row of the manifest, the name taken
# as it is written (a dot in it is a dot)
grammar_listed() {
  grammar_manifest | awk -F'\t' -v n="$1" '$1 == n { found = 1 } END { exit !found }'
}

# grammars_listed_or_stop SCRIPT NAME...: end the script SCRIPT with exit 2,
# saying which, when a NAME is not a row of the manifest (a name mistyped would
# otherwise be asked about as nothing and pass)
grammars_listed_or_stop() {
  local script=$1 name
  shift
  for name in "$@"; do
    if ! grammar_listed "$name"; then
      echo "$script: no grammar called $name in syntax/grammars.tsv: nothing done." >&2
      exit 2
    fi
  done
}

# grammar_subpath NAME: the directory of its repository the grammar NAME is in
# (the manifest's fifth column), or nothing
grammar_subpath() {
  grammar_manifest | awk -F'\t' -v n="$1" '$1 == n { print $5 }'
}

# grammar_corpus ROOT NAME: the directory of the test corpus of the grammar NAME in ROOT/build/grammar-sources/:
# test/corpus, tests/corpus or corpus, in the grammar's own directory of its repository or at the top; or nothing
grammar_corpus() {
  local top="$1/build/grammar-sources/$2" subpath directory corpus
  subpath=$(grammar_subpath "$2")
  for directory in "$top${subpath:+/$subpath}" "$top"; do
    for corpus in test/corpus tests/corpus corpus; do
      if [ -d "$directory/$corpus" ]; then
        echo "$directory/$corpus"
        return
      fi
    done
  done
}

# generate_parser DIR CLI: generate the parser of the grammar in the directory
# DIR again from its grammar.js with the tree-sitter program CLI, into
# DIR/src/parser.c; when that fails, say why and end the script, so that a
# grammar is never compiled from the parser it had before. grammar.js is a
# program of the grammar's: it runs shut in (run_shut_in), with no network, no
# environment, the system's programs to read, and a copy of DIR without any
# .git to write, of which only the parser and what goes with it are taken
# back; without bwrap, nothing is generated.
generate_parser() {
  local dir="$1" cli="$2" copy="$1.generate" file top_dir top real
  local files=(parser.c grammar.json node-types.json tree_sitter/parser.h tree_sitter/alloc.h tree_sitter/array.h)
  if ! command -v bwrap >/dev/null; then
    echo "No bwrap (bubblewrap) to run the grammar.js of $dir shut in: nothing is compiled." >&2
    exit 1
  fi
  # nothing is removed or written through a link of the checkout: src,
  # src/tree_sitter or a file taken back may be one that a hostile repository
  # commits, which would take the file elsewhere; the grammar's program runs
  # with only the copy to write in, so the checkout is as checked here until
  # the files are taken back
  top_dir="$(realpath -- "$dir")"
  if [ -L "$dir/src" ] || [ -L "$dir/src/tree_sitter" ]; then
    echo "$dir/src is, or holds, a link: the parser of $dir is not generated." >&2
    exit 1
  fi
  for file in "${files[@]}"; do
    if [ "$(realpath -m -- "$dir/src/$file")" != "$top_dir/src/$file" ]; then
      echo "$dir/src/$file is, or lies behind, a link: the parser of $dir is not generated." >&2
      exit 1
    fi
  done
  # each step is checked here: a caller may run this left of || or &&, where
  # set -e is off
  if ! { rm -rf "$copy" && mkdir -p "$copy" && rm -f "$dir/src/parser.c" &&
         (cd "$dir" && tar --exclude=.git -cf - .) | tar -x -C "$copy" &&
         rm -f "$copy/src/parser.c"; }; then
    echo "$dir could not be copied to generate its parser: nothing is compiled." >&2
    exit 1
  fi
  if ! run_shut_in "$cli" "$copy" "$cli" generate --js-runtime native > "$dir.generate.log" 2>&1 ||
     [ ! -f "$copy/src/parser.c" ]; then
    shown < "$dir.generate.log" >&2
    rm -rf "$copy"
    echo "The parser of $dir could not be generated from its grammar.js: nothing is compiled." >&2
    exit 1
  fi
  # only plain files within the copy, reached through no link, are taken
  # back: a link the program made (src, src/tree_sitter or the file) would
  # read one of the host
  top="$(realpath -- "$copy")"
  for file in "${files[@]}"; do
    real="$(realpath -e -- "$copy/src/$file" 2>/dev/null)" || continue
    if [ "$real" = "$top/src/$file" ] && [ -f "$real" ] && [ ! -L "$copy/src/$file" ]; then
      if ! { mkdir -p "$(dirname "$dir/src/$file")" && cp --remove-destination -- "$real" "$dir/src/$file"; }; then
        rm -rf "$copy"
        echo "$dir/src/$file could not be written: nothing is compiled." >&2
        exit 1
      fi
    fi
  done
  rm -rf "$copy"
  grep -v "single element" "$dir.generate.log" | shown >&2 || true
}

# grammar_inputs REPO SRC [FILE...]: the files of the repository REPO that
# compiling the grammar in its directory SRC reads, each once, as paths from
# REPO: its parser.c, its scanner and every header they include there, as the
# compiler finds them (a header beside them, one in tree_sitter/, one a
# relative path reaches), and the FILEs given (a grammar.js its parser is
# generated from). Nothing of the grammar is run: the compiler only reads. A
# name with a space or a colon in it is read whole: the compiler writes the
# space as "\ " and the colon only after the first, the target's.
grammar_inputs() {
  local repo="$1" src="$2" file include=()
  shift 2
  include=(-I"$src")
  # tree-sitter itself: its lib.c, with its include/ beside src/
  [ -d "$src/../include" ] && include+=(-I"$src/../include")
  {
    for file in "$src/parser.c" "$src/scanner.c" "$src/scanner.cc" "$src/lib.c"; do
      [ -f "$file" ] || continue
      case "$file" in
        *.cc) c++ -MM "${include[@]}" "$file" ;;
        *) cc -MM -std=c11 -D_POSIX_C_SOURCE=200112L -D_DEFAULT_SOURCE "${include[@]}" "$file" ;;
      esac | sed '1s/^[^:]*://; s/\\$//; s/\\ /\x01/g' | tr ' ' '\n' | tr '\001' ' '
    done
    for file in "$@"; do
      if [ -f "$repo/$file" ]; then echo "$repo/$file"; fi
    done
  } | while IFS= read -r file; do
    [ -n "$file" ] || continue
    file="$(realpath -- "$file")"
    case "$file" in "$(realpath -- "$repo")"/*) echo "${file#"$(realpath -- "$repo")"/}" ;; esac
  done | LC_ALL=C sort -u
}

# grammar_inputs_hash REPO SRC [FILE...]: the SHA-256 of what compiling the
# grammar in SRC reads (GRAMMAR_INPUTS): of the list of each file's path and
# SHA-256, so that a file renamed, added or changed changes it; nothing, and
# false, when a file cannot be read or there is none (SRC not there), which no
# record agrees with
grammar_inputs_hash() {
  local repo="$1" sums
  sums="$(grammar_inputs "$@" | (cd "$repo" && xargs -r -d '\n' sha256sum --))" || return 1
  [ -n "$sums" ] || return 1
  printf '%s\n' "$sums" | sha256sum | cut -d' ' -f1
}

# pristine_grammar DIR: the checkout in DIR put back to its commit
# (pristine_checkout) but for node_modules/, what its grammar.js requires,
# fetched there
pristine_grammar() { pristine_checkout "$1" node_modules; }

# grammar_checked NAME DIR RECORDED HASH: true when the checkout DIR of
# grammar NAME is its commit with nothing changed or added (node_modules/
# aside) and HASH, what compiling it reads (GRAMMAR_INPUTS_HASH), is the one
# the file RECORDED has for it; else says why, false
grammar_checked() {
  local name="$1" dir="$2" recorded="$3" found="$4"
  local changes
  changes="$(https_git -C "$dir" status --porcelain --ignored --untracked-files=all 2>/dev/null |
               grep -v "^.. node_modules/" || true)"
  if [ -n "$changes" ]; then
    echo "$dir has been changed, or has files of its own: delete it to fetch it again. Nothing is compiled." >&2
    return 1
  fi
  if [ -z "$found" ] || ! grep -qxF -- "$found  $name" "$recorded" 2>/dev/null; then
    echo "What $name compiles hashes as ${found:-nothing (a file of it could not be read)}, which" \
         "${recorded##*/} does not record. When its pin has moved, read what changed" \
         "(tools/check-grammar-sources.sh $name), then record it (tools/grammars.sh --record $name)." \
         "Nothing is compiled." >&2
    return 1
  fi
}

# patch_changes_grammar PATCH: true when the patch file PATCH changes a
# grammar.js, from which the grammar's parser is then generated again
patch_changes_grammar() {
  grep -q '^diff --git a/\(.*/\)\{0,1\}grammar\.js ' "$1" 2>/dev/null
}

# grammar_required NAME: the manifest's rows of what the grammar.js of the
# grammar NAME requires (NAME/node_modules/OTHER), whole
grammar_required() {
  grammar_manifest | awk -F'\t' -v n="$1/" 'index($1, n) == 1'
}

# grammar_stamp ROOT NAME COMMIT SUBPATH CLI: one line that changes with
# everything the library of the grammar NAME (at COMMIT, in the directory
# SUBPATH of its repository) of ROOT's manifest is made from: the commit and
# the directory, the compiler's flags and the headers it is given, the patch
# of ROOT/syntax/patches/, and when that changes its grammar.js the
# tree-sitter program CLI (by its CLI.sha256) and the rows of what that
# grammar.js requires. A library whose stamp is the one this gives is built
# already.
grammar_stamp() {
  local root="$1" name="$2" commit="$3" subpath="$4" cli="$5" patch="$1/syntax/patches/$2.patch" stamp
  stamp="$commit${subpath:+ in $subpath} ${grammar_cflags[*]}"
  stamp="$stamp $(cat "$root/syntax/safe-ctype.h" "$root/syntax/counted-memory.h" | sha256sum | cut -c1-16)"
  if [ -f "$patch" ]; then
    stamp="$stamp $(sha256sum < "$patch" | cut -c1-16)"
    if patch_changes_grammar "$patch"; then
      stamp="$stamp generated by $(cat "$cli.sha256" 2>/dev/null) from"
      stamp="$stamp $(grammar_required "$name" | sha256sum | cut -c1-16)"
    fi
  fi
  [ ! -f "$root/build/grammar-sources/$name/${subpath:+$subpath/}src/scanner.cc" ] ||
    stamp="$stamp c++ ${grammar_cxxflags[*]}"
  echo "$stamp"
}

# grammar_inputs_of ROOT NAME SUBPATH: the SHA-256 of what compiling the row
# NAME (its manifest row's subdirectory SUBPATH) of ROOT's syntax/grammars.tsv
# reads, from its checkout in ROOT/build/grammar-sources/ as it is
grammar_inputs_of() {
  local root="$1" name="$2" subpath="$3" dir="$1/build/grammar-sources/$2" extra=()
  case "$name" in
    tree-sitter) grammar_inputs_hash "$dir" "$dir/lib/src" ;;
    */*) grammar_inputs_hash "$dir" "$dir/src" grammar.js ;;
    *)
      if patch_changes_grammar "$root/syntax/patches/$name.patch"; then extra=(grammar.js); fi
      grammar_inputs_hash "$dir" "$dir/${subpath:+$subpath/}src" ${extra[@]+"${extra[@]}"} ;;
  esac
}

# prepare_grammar ROOT NAME SUBPATH CLI: the checkout of grammar NAME in
# ROOT/build/grammar-sources/ made ready to compile: put back to its commit
# when it is patched, refused unless it is that commit with nothing changed
# and hashes as ROOT/syntax/grammar-inputs.sha256 records (what its
# grammar.js requires too), then patched as ROOT/syntax/patches/ says, its
# parser generated again with the tree-sitter program CLI when the patch
# changes its grammar.js. False, having said why, when refused, and when the
# patch changes the grammar.js of a grammar in a directory of its repository,
# whose parser is not generated again here.
prepare_grammar() {
  local root="$1" name="$2" subpath="$3" cli="$4" dir="$1/build/grammar-sources/$2"
  local patch="$root/syntax/patches/$2.patch" recorded="$root/syntax/grammar-inputs.sha256" required
  if [ -f "$patch" ]; then
    if [ -n "$subpath" ] && patch_changes_grammar "$patch"; then
      echo "syntax/patches/$name.patch changes a grammar.js, but $name is in $subpath of its repository, whose" \
           "parser is not generated again: nothing is compiled." >&2
      return 1
    fi
    pristine_grammar "$dir" || return 1
  fi
  grammar_checked "$name" "$dir" "$recorded" "$(grammar_inputs_of "$root" "$name" "$subpath")" || return 1
  if [ -f "$patch" ]; then
    https_git -C "$dir" apply "$patch" || return 1
    if patch_changes_grammar "$patch"; then
      for required in $(grammar_required "$name" | cut -f1); do
        grammar_checked "$required" "$root/build/grammar-sources/$required" "$recorded" \
                        "$(grammar_inputs_of "$root" "$required" "")" || return 1
      done
      echo "  patching $name and generating its parser" >&2
      generate_parser "$dir" "$cli"
    else
      echo "  patching $name" >&2
    fi
  fi
}

# run_shut_in READABLE WRITABLE COMMAND...: COMMAND run in bubblewrap, as
# fuzzing runs a grammar's code: no network, no environment but HOME, PATH
# and the sanitizers' options, the system's programs and READABLE to read,
# and nothing but WRITABLE (made first) to write; a relative READABLE or
# WRITABLE is taken from the current directory
run_shut_in() {
  local readable="$1" writable="$2"
  shift 2
  case "$readable" in /*) ;; *) readable="$PWD/$readable" ;; esac
  case "$writable" in /*) ;; *) writable="$PWD/$writable" ;; esac
  mkdir -p "$writable"
  bwrap --unshare-all --die-with-parent --new-session --clearenv \
        --setenv HOME /tmp --setenv PATH /usr/bin \
        --setenv ASAN_OPTIONS "${ASAN_OPTIONS:-}" --setenv UBSAN_OPTIONS "${UBSAN_OPTIONS:-}" \
        --tmpfs /tmp --proc /proc --dev /dev \
        --ro-bind /usr /usr --symlink usr/lib64 /lib64 --symlink usr/lib /lib --symlink usr/bin /bin \
        --ro-bind "$readable" "$readable" --bind "$writable" "$writable" --chdir "$writable" -- "$@"
}
