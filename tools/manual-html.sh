#!/usr/bin/env bash
# tools/manual-html.sh --- The manual as web pages, by Tuatara's own Org export.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# Refresh the generated tables (tools/manual-tables.sh) and write
# build/manual/: a page for each chapter, index.html, all.html with every
# chapter on one page, the stylesheet, manual.js and the icon.
# Given a package's repository (../tuatara-packages/tuatara-palimpsest), make
# that package's manual from its doc/manual/ into its build/manual/ instead.
# The work is done in tools/manual-html.lisp, in the toolbox.
# Usage: tools/manual-html.sh [PACKAGE-DIRECTORY]
set -euo pipefail
package=${1:+$(cd "$1" && pwd)/}
cd "$(dirname "$0")/.."
. tools/inside.sh
tools/manual-tables.sh ${package:+"$package"} > /dev/null
# none of your own templates or settings in what is made: tools/manual-html.lisp fences them off
in_tree TUATARA_PACKAGE="$package" '(list :tuatara/defaults :tuatara/frontend-fake :tuatara/program)' \
  '(load "tools/manual-html.lisp")' \
  '(tuatara.manual-html:run-html (asdf:system-source-directory :tuatara)
     :package (tuatara.this-tree:environment-directory "TUATARA_PACKAGE"))'
