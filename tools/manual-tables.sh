#!/usr/bin/env bash
# tools/manual-tables.sh --- The manual's reference tables, from the program itself.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# Generate the manual's reference tables from the program itself: every
# command with its keys, every setting with its default and the values it
# takes, every face. Writes doc/manual/generated/, puts the rows into the
# lines "#+table: commands NAME ..." of each chapter as
# doc/manual/generated/NN-name.org, and says which names no chapter covers
# yet. A chapter line "#+table: all-settings", "#+table: all-commands" or
# "#+table: mode-commands" takes every row of that kind. Each chapter also
# gets links to the chapters before and after it, in the order of
# OUTLINE.org. Given a package's repository
# (../tuatara-packages/tuatara-palimpsest), the tables are that package's
# (its own commands, settings and faces, the package loaded from there) and
# its doc/manual/ is written instead. The work is done in
# tools/manual-tables.lisp, in the toolbox.
# Usage: tools/manual-tables.sh [PACKAGE-DIRECTORY]
set -euo pipefail
package=${1:+$(cd "$1" && pwd)/}
cd "$(dirname "$0")/.."
. tools/inside.sh
in_tree TUATARA_PACKAGE="$package" '(list :tuatara/defaults :tuatara/frontend-fake :tuatara/program)' \
  '(load "tools/manual-tables.lisp")' \
  '(tuatara.manual-tables:run (asdf:system-source-directory :tuatara)
     :package (tuatara.this-tree:environment-directory "TUATARA_PACKAGE"))'
