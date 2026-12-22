#!/usr/bin/env bash
# tools/benchmark/run.sh --- Compare Tuatara with Emacs, Neovim and Helix on large files.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
#
# Usage: tools/benchmark/run.sh [--trial] [--replace [--film]] [harness options...]
#
# Makes the benchmark's files (tools/benchmark/make-data.py), runs every
# editor on them in a pseudo-terminal (tools/benchmark/harness.py), each one
# pinned to the reference environment's processors and capped to its memory
# in a systemd user scope (tools/benchmark/reference-env.sh), and writes the report
# (tools/benchmark/report.py). Run it on an idle machine; the full run takes
# three hours or more. --trial makes small files and runs two repetitions with
# fewer keys, a few minutes per editor, to see that everything works.
# --replace does the replace run on a copy of the gigantic table instead,
# once for each editor in a full HD terminal (192 by 54), each step given an
# hour: fox replaced by cat everywhere, a sentence typed into a new buffer
# while it runs, back to the file, saved, and the replacement undone
# (replace-results.jsonl, replace-report.md; with --trial on the small
# files, trial-replace-...). The copy needs as much free disk again.
# --film after --replace also records each editor's screen and makes
# replace-film.mp4 of them side by side (tools/benchmark/film.py, which
# needs Pillow and ffmpeg).
# Options after them are passed to the harness (see its --help), for example
# --editors emacs,tuatara or --files csv.
#
# Where things go (BENCH_WORK, default ~/.cache/tuatara-benchmark):
#   data/ or trial-data/   the generated files, kept for the next run;
#   scratch/               each editor's empty home, made afresh for each run and removed
#                          after it unless --keep-homes is given;
#   results.jsonl, report.md (trial-results.jsonl, trial-report.md).
# Set BENCH_EMACS_VLF to a directory holding vlf.el to give Emacs vlf, and
# BENCH_TUATARA to measure another build of Tuatara than build/tuatara.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
. "$here/reference-env.sh"
# absolute: the editors are started in homes of their own, where a relative path names nothing
work=$(realpath -m -- "${BENCH_WORK:-${XDG_CACHE_HOME:-$HOME/.cache}/tuatara-benchmark}")
prefix=""
sizes=()
options=()
if [ "${1:-}" = --trial ]; then
  shift
  prefix=trial-
  sizes=(--csv-mb 40 --huge-mb 200 --log-mb 5 --org-mb 1 --json-mb 2)
  options=(--repetitions 2 --typing-keys 40 --page-keys 15)
fi
data="$work/${prefix}data"
film=""
if [ "${1:-}" = --replace ]; then
  shift
  prefix=${prefix}replace-
  options=(--scenario replace --files huge --repetitions 1 --editors emacs,neovim,helix,tuatara
           --rows 54 --columns 192 --limit 3600)
  if [ "${1:-}" = --film ]; then
    shift
    film="$work/${prefix}casts"
    options+=(--record "$film")
  fi
fi
if [ ! -x "${BENCH_TUATARA:-$root/build/tuatara}" ]; then
  echo "No Tuatara build: run tools/build-image.sh first." >&2
  exit 1
fi
# the editors asked for are looked for by the harness, before its first run; the film's tools here, before the
# hours of the run and not after
programs=(taskset systemd-run python3)
[ -n "$film" ] && programs+=(ffmpeg)
for program in "${programs[@]}"; do
  command -v "$program" >/dev/null || { echo "$program is not installed." >&2; exit 1; }
done
if [ -n "$film" ] && ! python3 -I -c 'import PIL' 2>/dev/null; then
  echo "Pillow (python3-pillow) is not installed: --film needs it." >&2
  exit 1
fi
# Tuatara opens files in the temporary directories read-only, as come from outside
case "$work/" in
  /tmp/*|/var/tmp/*|"${TMPDIR:-/tmp}"/*)
    echo "BENCH_WORK must not be in a temporary directory: Tuatara opens files there read-only." >&2; exit 1 ;;
esac
mkdir -p "$work"
# the last run's recordings go only once nothing refuses this one
[ -n "$film" ] && rm -rf "$film"
python3 -I "$here/make-data.py" "$data" "${sizes[@]}"
taskset -c "$reference_spare" python3 -I "$here/harness.py" \
  --data "$data" --scratch "$work/scratch" --out "$work/${prefix}results.jsonl" \
  --wrap "$reference_wrap" "${options[@]}" "$@"
python3 -I "$here/report.py" "$work/${prefix}results.jsonl" > "$work/${prefix}report.md"
if [ -n "$film" ]; then
  python3 -I "$here/film.py" "$work/${prefix}results.jsonl" "$film" "$work/${prefix}film.mp4"
  echo "Film: $work/${prefix}film.mp4"
fi
keep=""
for argument in "$@"; do [ "$argument" = --keep-homes ] && keep=1; done
if [ -n "$keep" ]; then
  echo "Homes: $work/scratch"
else
  rm -rf "$work/scratch"
fi
echo "Report: $work/${prefix}report.md"
