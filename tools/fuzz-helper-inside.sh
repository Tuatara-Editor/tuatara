# tools/fuzz-helper-inside.sh --- Build and fuzz the syntax helper, inside the toolbox.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# shellcheck shell=bash source-path=SCRIPTDIR/..
# Run by tools/fuzz-helper.sh, inside the container it names, in one of two
# ways.
#   build TREE-SITTER ROOT OUT [FLAGS...]
#     builds the helper with the sanitizers, and FLAGS, into OUT.
#   fuzz HELPER GRAMMARS ROUNDS SEED LOG FUZZER CONNECTIONS
#     sends HELPER the fuzzer's requests, held to the run's limits.
set -euo pipefail
kind=$1; shift
case "$kind" in
  build)
    ts=$1; root=$2; out=$3
    shift 3
    . "$root/tools/grammar-build.sh"
    compile_helper "$root" "$ts" "$out/tuatara-syntax-helper" "${sanitize_flags[@]}" "$@"
    ;;
  fuzz)
    helper=$1; grammars=$2; rounds=$3; seed=$4; log=$5; fuzzer=$6; connections=$7
    # shellcheck source=tools/fuzz-limits.sh
    . "$(dirname "$0")/fuzz-limits.sh"
    fuzz_limits
    exec "${fuzz_held[@]}" python3 -I "$fuzzer" "$helper" "$grammars" "$rounds" "$seed" "$log" "$connections"
    ;;
  *) echo "Usage: tools/fuzz-helper-inside.sh build|fuzz ARGUMENTS..." >&2; exit 2 ;;
esac
