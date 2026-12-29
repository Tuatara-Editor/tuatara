# tools/fuzz-grammars-inside.sh --- Compile and fuzz a grammar, inside the toolbox.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# shellcheck shell=bash source-path=SCRIPTDIR/..
# Run by tools/fuzz-grammars.sh, inside the toolbox when there is one, in one
# of three ways.
#   harness TREE-SITTER OUT CFLAGS...
#     compiles tools/grammar-hostile.c with the sanitizers into OUT.
#   hostile SRC LIB NAME ROUNDS HARNESS ROOT GRAMMAR SUBPATH SEED TEXT...
#     compiles a grammar with the sanitizers into LIB, beside HARNESS, and
#     parses the hostile texts with it, shut in with nothing to read but the
#     directory of HARNESS and copies of the TEXT files made there.
#   fuzz SRC LIB BUILD CASES CLI NAME ITERATIONS SAMPLES ROOT GRAMMAR SUBPATH
#     compiles a grammar with its assertions and runs tree-sitter's fuzzer on
#     its corpus and samples.
set -euo pipefail
kind=$1; shift
case "$kind" in
  harness)
    ts=$1; out=$2; shift 2
    cc "$@" -std=c11 -D_POSIX_C_SOURCE=200112L -D_DEFAULT_SOURCE -I"$ts/lib/include" -I"$ts/lib/src" \
       "$ts/lib/src/lib.c" tools/grammar-hostile.c -ldl -o "$out/grammar-hostile"
    ;;
  hostile)
    src=$1; lib=$2; name=$3; rounds=$4; harness=$5; root=$6; gname=$7; subpath=$8; seed=$9; shift 9
    . "$root/tools/grammar-build.sh"
    . "$root/tools/fuzz-limits.sh"
    fuzz_limits
    # from its pinned commit as recorded, patched as the build patches it
    prepare_grammar "$root" "$gname" "$subpath" "$root/build/tools/tree-sitter" || exit 3
    compile_grammar "$src" "$lib" --sanitize
    # the texts copied beside the harness: the grammar's code, a third party's,
    # is shown nothing else of the tree
    work="$(dirname "$harness")"
    copies="$work/texts-$name"
    texts=()
    rm -rf "$copies"; mkdir -p "$copies"
    for text in "$@"; do
      texts+=("$copies/${#texts[@]}.txt")
      cp -- "$text" "${texts[-1]}"
    done
    exec "${fuzz_held[@]}" bash -c ". \"\$0\"; run_shut_in \"\$@\"" "$root/tools/grammar-build.sh" \
      "$work" "$root/build/fuzz/scratch" "$harness" "$lib" "$name" "$rounds" "$seed" ${texts[@]+"${texts[@]}"}
    ;;
  fuzz)
    src=$1; lib=$2; build=$3; cases=$4; cli=$5; name=$6; iterations=$7; samples=$8; root=$9; gname=${10}
    subpath=${11}
    # shellcheck source=tools/grammar-build.sh
    . "$build"
    . "$root/tools/fuzz-limits.sh"
    fuzz_limits
    # from its pinned commit as recorded, patched as the build patches it
    prepare_grammar "$root" "$gname" "$subpath" "$cli" || exit 3
    compile_grammar "$src" "$lib" --assertions
    # the samples as cases, each expecting the tree the grammar gives it; the
    # text of a case ends before the line end ahead of its divider, so one
    # more goes after the sample
    if [ -n "$samples" ]; then
      bar=$(printf "%080d" 0 | tr 0 =) dashes=$(printf "%080d" 0 | tr 0 -)
      for sample in "$samples"/*.txt; do
        [ -f "$sample" ] || continue
        sample_name=$(basename "$sample" .txt)
        tree=$(run_shut_in "$root/build" "$cases" "$cli" parse --no-ranges --lib-path "$lib" --lang-name "$name" \
                 "$sample" 2>/dev/null || true)
        { printf "%s\n%s\n%s\n" "$bar" "$sample_name" "$bar"; cat "$sample"
          printf "\n%s\n\n%s\n" "$dashes" "$tree"; } > "$cases/test/corpus/sample-$sample_name.txt"
      done
    fi
    # a grammar gone wrong can build without end: 8 GB at most, then it fails
    ulimit -v 8000000
    # the grammar's code is shown the built tools, its library and the samples, all in build/, nothing else
    "${fuzz_held[@]}" bash -c ". \"\$0\"; run_shut_in \"\$@\"" "$build" "$root/build" "$cases" \
      "$cli" fuzz --lib-path "$lib" --lang-name "$name" --iterations "$iterations" --edits 3
    ;;
  *) echo "Usage: tools/fuzz-grammars-inside.sh harness|hostile|fuzz ARGUMENTS..." >&2; exit 2 ;;
esac
