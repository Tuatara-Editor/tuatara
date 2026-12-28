#!/usr/bin/env bash
# tools/manual-moved.sh --- Pages at a manual's old addresses that lead on to its new ones.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
#
# Usage: tools/manual-moved.sh OLD NEW
#
# A chapter's page is named by its number and its title, so its address changes
# when a chapter is put in before it. For each page NUMBER-TITLE.html in the
# directory OLD, the pages published until now, that the directory NEW has no
# page of the same name for, a small page of that name is written in NEW. It
# leads to the page of NEW with that title, at the same heading. A page whose
# title is gone, or stands there twice, is named and left out.
# tools/manual-publish.sh runs it.
set -euo pipefail
usage="Usage: tools/manual-moved.sh OLD NEW"
old="${1:?$usage}"
new="${2:?$usage}"
shopt -s nullglob
# the pages of NEW as they were made, before any is added here
made=("$new"/[0-9][0-9]-*.html)
for page in "$old"/[0-9][0-9]-*.html; do
  name="${page##*/}"
  [ -e "$new/$name" ] && continue
  found=()
  for candidate in "${made[@]}"; do
    candidate="${candidate##*/}"
    if [ "${candidate#??-}" = "${name#??-}" ]; then found+=("$candidate"); fi
  done
  if [ ${#found[@]} -ne 1 ]; then echo "$name leads nowhere now"; continue; fi
  cat > "$new/$name" <<PAGE
<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<title>This page has moved</title>
<link rel="canonical" href="${found[0]}">
<script>location.replace("${found[0]}" + location.hash);</script>
<noscript><meta http-equiv="refresh" content="0; url=${found[0]}"></noscript>
</head>
<body><p>This page has moved to <a href="${found[0]}">${found[0]}</a>.</p></body>
</html>
PAGE
done
