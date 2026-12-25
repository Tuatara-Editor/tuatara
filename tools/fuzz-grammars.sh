#!/usr/bin/env bash
# tools/fuzz-grammars.sh --- Fuzz the tree-sitter grammars.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# Fuzz the grammars of syntax/grammars.tsv, or those named, with the fuzzer of
# the pinned tree-sitter program (in the toolbox when there is one): each case
# of a grammar's own test corpus is edited at random, parsed again after every
# edit, and the tree compared with the one the corpus expects once the edits are
# undone. A crash, a hang or a tree that differs is a failure; a case whose
# first parse already differs (a corpus written for another version of
# tree-sitter) is counted apart, not fuzzed, and a grammar left with no case to
# fuzz fails, as nothing is known of it. The samples of a grammar's
# languages in test/languages.lisp are cases too, each expecting the tree the
# grammar gives it now: a grammar without a corpus of its own is fuzzed on them
# alone. The grammar is compiled as tools/grammars.sh compiles it
# (tools/grammar-build.sh, a scanner in C++ too), its assertions kept to find
# more.
# A grammar's pin is moved only after this passes for it.
#
# With --hostile, each grammar with a scanner (or each named) is compiled as it
# is built, its patches applied, but with AddressSanitizer and
# UndefinedBehaviorSanitizer, as are tree-sitter and tools/grammar-hostile.c,
# which parses texts made to be hard on a scanner (ROUNDS of them, 300 by
# default: random octets, text not UTF-8, nesting thousands deep, a line of a
# megabyte, the samples and the corpus cut and spliced), each edited and parsed
# again. The first fault a sanitizer sees fails the grammar, the log saying
# where (an empty copy from a null pointer and an unaligned number aside, which
# this processor does safely). Each run is held to 30 minutes of the processor,
# 4 GB of memory as the sanitizer counts it, an hour in all, at a low priority.
# Each grammar is first put back to its pinned commit, checked against
# syntax/grammar-inputs.sha256 and patched, as tools/grammars.sh does; its code
# runs in bubblewrap, with no network, the sources to read and nothing but a
# scratch directory to write. The hostile texts are made from SEED (the time
# unless given, or $FUZZ_SEED), said with each result, so that a failure is made
# again with --seed.
# Usage: tools/fuzz-grammars.sh [-n ITERATIONS] [NAME...]
#        tools/fuzz-grammars.sh --hostile [-n ROUNDS] [--seed SEED] [NAME...]
set -euo pipefail
cd "$(dirname "$0")/.."
. tools/inside.sh
. tools/grammar-build.sh
iterations=200 hostile="" seed="${FUZZ_SEED:-$(date +%s)}"
counted=""
usage() {
  echo "Usage: tools/fuzz-grammars.sh [-n ITERATIONS] [NAME...]" >&2
  echo "       tools/fuzz-grammars.sh --hostile [-n ROUNDS] [--seed SEED] [NAME...]" >&2
  exit 2
}
while [ $# -gt 0 ]; do
  case "$1" in
    --hostile) hostile=1 ;;
    -n) [ $# -ge 2 ] || usage; iterations=$2 counted=1; shift ;;
    --seed) [ $# -ge 2 ] || usage; seed=$2; shift ;;
    *) break ;;
  esac
  shift
done
if [ -n "$hostile" ] && [ -z "$counted" ]; then iterations=300; fi
# no round at all would pass
[[ "$iterations" =~ ^[1-9][0-9]*$ ]] || usage
grammars_listed_or_stop tools/fuzz-grammars.sh "$@"
tools/grammars.sh
mkdir -p build/fuzz/cases build/tools/fuzz-lib
names=("$@")
if [ ${#names[@]} -eq 0 ]; then
  mapfile -t names < <(grammar_manifest |
    awk -F'\t' 'NF >= 4 && $1 != "tree-sitter" && $1 != "tree-sitter-cli" && $1 !~ /\// { print $1 }')
  # hostile texts are for the scanners, the code of a grammar's own
  if [ -n "$hostile" ]; then
    mapfile -t names < <(for name in "${names[@]}"; do
      subpath=$(grammar_subpath "$name")
      ls "build/grammar-sources/$name${subpath:+/$subpath}"/src/scanner.c* >/dev/null 2>&1 && echo "$name"
    done)
  fi
fi
if [ ${#names[@]} -eq 0 ]; then
  echo "tools/fuzz-grammars.sh: no grammar to fuzz: nothing done." >&2
  exit 1
fi
# the samples of test/languages.lisp, by grammar: build/fuzz/samples/GRAMMAR/LANGUAGE.txt
rm -rf build/fuzz/samples
python3 -I - <<'EOF'
import glob, os, re
grammar_of = {}
for path in ['lisp/modes/languages.lisp'] + sorted(glob.glob('lisp/modes/more-languages-*.lisp')):
    text = open(path, encoding='utf-8').read()
    for m in re.finditer(r'\(define-language\s+([^\s()]+)\s+"(?:[^"\\]|\\.)*"\s+:grammar\s+"([^"]+)"', text):
        grammar_of[m.group(1)] = m.group(2)
text = open('test/languages.lisp', encoding='utf-8').read()
i = text.index("(defparameter *language-samples*")
i = text.index("'(", i) + 2
while True:
    while text[i].isspace(): i += 1
    if text[i] == ')': break
    assert text[i] == '(', text[i:i + 40]
    j = i + 1
    while not text[j].isspace(): j += 1
    language = text[i + 1:j]
    while text[j].isspace(): j += 1
    assert text[j] == '"', text[i:i + 40]
    j += 1
    out = []
    while text[j] != '"':
        if text[j] == '\\': j += 1
        out.append(text[j]); j += 1
    j += 1
    while text[j].isspace(): j += 1
    assert text[j] == ')', text[i:j + 1]
    i = j + 1
    grammar = grammar_of.get(language)
    if grammar:
        directory = os.path.join('build/fuzz/samples', grammar)
        os.makedirs(directory, exist_ok=True)
        with open(os.path.join(directory, language + '.txt'), 'w', encoding='utf-8') as f:
            f.write(''.join(out))
EOF
failed=0
if [ -n "$hostile" ]; then
  work="$PWD/build/fuzz/hostile"
  mkdir -p "$work"
  inside bash -euo pipefail tools/fuzz-grammars-inside.sh harness "$PWD/build/grammar-sources/tree-sitter" "$work" \
    "${sanitize_flags[@]}"
  for name in "${names[@]}"; do
    subpath=$(grammar_subpath "$name")
    src="$PWD/build/grammar-sources/$name${subpath:+/$subpath}/src"
    log="build/fuzz/$name.hostile.log"
    start=$(date +%s)
    # the texts the grammar is tried on besides the made ones: its samples and corpus
    corpus=$(grammar_corpus "$PWD" "$name")
    texts=()
    for from in "$PWD/build/fuzz/samples/$name" ${corpus:+"$corpus"}; do
      [ -d "$from" ] || continue
      mapfile -d '' -t -O ${#texts[@]} texts < <(find "$from" -type f -print0 | LC_ALL=C sort -z)
    done
    if inside bash -euo pipefail tools/fuzz-grammars-inside.sh hostile "$src" "$work/$name.so" "${name//-/_}" \
       "$iterations" "$work/grammar-hostile" "$PWD" "$name" "$subpath" "$seed" \
       ${texts[@]+"${texts[@]}"} > "$log" 2>&1; then
      echo "$name: passed, seed $seed, $(tail -1 "$log" | sed "s/^[^:]*: //") ($(( $(date +%s) - start )) s)"
    else
      status=$?
      why=$(grep -a -m1 -E "ERROR: AddressSanitizer|runtime error:|SUMMARY:" "$log" || true)
      echo "$name: FAILED with seed $seed" \
        "($([ "$status" -eq 124 ] && echo "no end in an hour" || echo "exit $status")${why:+: $why}), see $log"
      failed=1
    fi
  done
  exit $failed
fi
for name in "${names[@]}"; do
  # a grammar in a directory of its repository (the manifest's fifth column)
  subpath=$(grammar_subpath "$name")
  dir="build/grammar-sources/$name${subpath:+/$subpath}"
  corpus=$(grammar_corpus "$PWD" "$name")
  samples=""
  if [ -d "build/fuzz/samples/$name" ]; then samples="$PWD/build/fuzz/samples/$name"; fi
  if [ -z "$corpus" ] && [ -z "$samples" ]; then
    echo "$name: NOTHING FUZZED, it has no test corpus or sample"
    failed=1
    continue
  fi
  start=$(date +%s)
  log="build/fuzz/$name.log"
  lib="$PWD/build/tools/fuzz-lib/$name.so"
  # the fuzzer is run where the corpus is all it finds, so that it takes the
  # grammar compiled here rather than compiling it itself
  cases="$PWD/build/fuzz/cases/$name"
  mkdir -p "$cases/test"
  rm -rf "$cases/test/corpus"
  mkdir "$cases/test/corpus"
  if [ -n "$corpus" ]; then cp -r "$corpus"/. "$cases/test/corpus/"; fi
  if inside bash -euo pipefail tools/fuzz-grammars-inside.sh fuzz "$PWD/$dir/src" "$lib" "$PWD/tools/grammar-build.sh" \
     "$cases" "$PWD/build/tools/tree-sitter" "${name//-/_}" "$iterations" "$samples" "$PWD" "$name" "$subpath" \
     > "$log" 2>&1; then
    status=0
  else
    status=$?
  fi
  total=$(grep -a -c -E '^ +[0-9]+\. .* - corpus - ' "$log" || true)
  first=$(grep -a -c '^Incorrect initial parse' "$log" || true)
  edited=$(grep -a -c -E '^Incorrect parse for .* - seed [0-9]+' "$log" || true)
  aside=""
  if [ "$first" -gt 0 ]; then aside=", $first whose first parse differs from the corpus left out"; fi
  if [ "$status" -ne 0 ]; then
    echo "$name: FAILED ($([ "$status" -eq 124 ] && echo "no end in an hour" || echo "exit $status")), see $log"
    failed=1
  elif [ "$edited" -gt 0 ]; then
    echo "$name: FAILED, $edited of $total cases parsed wrongly after edits$aside, see $log"
    failed=1
  elif [ "$total" -le "$first" ]; then
    echo "$name: NOTHING FUZZED, $total cases found$aside, see $log"
    failed=1
  else
    echo "$name: passed, $iterations rounds of edits on each of $((total - first)) cases$aside," \
      "${corpus:+its corpus}${corpus:+${samples:+ and }}${samples:+the samples} ($(( $(date +%s) - start )) s)"
  fi
done
exit $failed
