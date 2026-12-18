#!/usr/bin/env bash
# tools/test.sh --- Run the test suite.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# The suite runs in the toolbox when there is one (tools/inside.sh).
# Usage: tools/test.sh
# TUATARA_TEST_MODAL=off tools/test.sh runs the suite with the modal layer off.
# TUATARA_BUDGETS=report tools/test.sh only reports time budgets, and garbage
# budgets on a processor other than x86-64, for a machine shared with others.
set -euo pipefail
cd "$(dirname "$0")/.."
. tools/inside.sh
# the Lisp libraries, Parachute's among them, are the archives the list pins
tools/lisp-archives.sh check
tools/grammars.sh
tools/terminal-library.sh
# The tests refuse scratch paths under the real home (test/fences.lisp), so
# their temporary files go to /var/tmp/tuatara-work, a directory of this
# account alone (one made before with a wider mode is narrowed).
tmp=/var/tmp/tuatara-work
inside bash -c '. tools/inside.sh; [ -d "$1" ] && [ ! -L "$1" ] && [ -O "$1" ] && chmod 700 "$1"
  private_directory "$1"' private "$tmp"
# ASDF finds Tuatara's systems in this tree alone, whatever source registry
# the machine has: a worktree tests itself, and a new machine needs none.
# A 4 GB heap: SBCL's default of 1 GB fills up late in the run, and the tests
# that check for room before large edits then fail though they pass alone.
inside env TMPDIR="$tmp/" TUATARA_TEST_MODAL="${TUATARA_TEST_MODAL:-}" TUATARA_BUDGETS="${TUATARA_BUDGETS:-}" \
  CL_SOURCE_REGISTRY="(:source-registry (:tree \"$(pwd)/\") :ignore-inherited-configuration)" \
  sbcl --dynamic-space-size 4GB --non-interactive --load test/run.lisp
