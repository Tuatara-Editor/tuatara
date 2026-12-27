#!/usr/bin/env bash
# tools/check-updates.sh --- Report the pinned dependencies that have newer versions.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# Compare what Tuatara is built with against what is published upstream, and
# write the result to build/bumpcheck.org:
#   - tree-sitter and each grammar of syntax/grammars.tsv: the pinned commit
#     against the repository's newest commit and newest version tag, and the
#     tree-sitter program's release against the newest;
#   - the mirror of the grammars that are not on GitHub (grammar_mirror in
#     tools/grammar-build.sh): that its weekly update has succeeded within
#     three weeks;
#   - Ghostty and Zig of lisp/terminal/library.pin, and Ghostty's security
#     advisories published since the pinned commit whose fix it does not
#     hold (asked of GitHub's API, by gh or without a token);
#   - the Quicklisp release installed against the newest;
#   - the SBCL build/tuatara was saved with against the newest release;
#   - the csvdt release tools/toolbox-setup.sh installs against the newest,
#     which the csvdt package's own pin follows;
#   - what tools/appimage.sh uses: appimagetool, the AppImage runtime and the
#     list of libraries left out;
#   - the GitHub Actions of .github/workflows/, each pinned to a commit with its
#     version in a comment after it or on the line above: that the version's tag
#     still points at the commit (a tag moved or gone is a sign of a takeover)
#     and the newest release, asked of the repository by git ls-remote; one
#     commented by a branch is compared with the branch's newest commit;
#   - the Ubuntu, Fedora and Arch images of tools/containers.sh, whose digest
#     changes with each rebuilt image (security updates), asked of the
#     registry by skopeo.
# Nothing is changed: a pin is moved by hand, a grammar's only after its
# colouring rules are checked against the new version and
# tools/fuzz-grammars.sh passes for it. Only names and versions are asked of
# the servers (git ls-remote, the Quicklisp release list, the image's
# digest, the advisories). What could not be asked is listed and counted apart,
# never as newer; when no server answered at all, the last report is kept and
# the exit status is 1, and once that report is more than three weeks old the
# desktop shows a notice of it. When the list of newer versions or advisories
# differs from the last report, the desktop shows a notice too.
#
# tools/check-updates.sh --install runs it once a week from now on: writes a
# systemd user service and timer (tuatara-check-updates) under
# ~/.config/systemd/user/ and starts the timer; a week missed while the
# computer was off is caught up at the next start. Run it again after moving
# the project. --remove stops the timer and takes both away.
# Usage: tools/check-updates.sh [--install | --remove]
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
. "$root/tools/fetch.sh"
units="${XDG_CONFIG_HOME:-$HOME/.config}/systemd/user"
unit=tuatara-check-updates

case "${1:-}" in
  --install)
    mkdir -p "$units"
    cat > "$units/$unit.service" <<EOF
[Unit]
Description=Report Tuatara's pinned dependencies that have newer versions

[Service]
Type=oneshot
ExecStart="$root/tools/check-updates.sh"
EOF
    cat > "$units/$unit.timer" <<EOF
[Unit]
Description=Check Tuatara's dependencies for newer versions once a week

[Timer]
OnCalendar=weekly
Persistent=true
RandomizedDelaySec=1h

[Install]
WantedBy=timers.target
EOF
    systemctl --user daemon-reload
    systemctl --user enable --now "$unit.timer"
    echo "Installed $units/$unit.{service,timer}; next check:"
    systemctl --user list-timers "$unit.timer" --no-pager | sed -n 2p
    exit 0 ;;
  --remove)
    systemctl --user disable --now "$unit.timer" 2>/dev/null || true
    rm -f "$units/$unit.service" "$units/$unit.timer"
    systemctl --user daemon-reload
    echo "Removed $unit.{service,timer}"
    exit 0 ;;
  "") ;;
  *) echo "Usage: tools/check-updates.sh [--install | --remove]" >&2; exit 2 ;;
esac

report="$root/build/bumpcheck.org"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

# the newest version tag among the refs on standard input (v1.2.3, 1.2.3, ...),
# after the prefix $1 when one is given (vt-1.2.3)
newest_tag() {
  sed -n 's|^[0-9a-f]*\trefs/tags/\([^^]*\)$|\1|p' | { grep -E "^${1:-}v?[0-9]+(\.[0-9]+)+$" || true; } | sort -V |
    tail -1
}
# the newest release named by its date (20251108) among the refs on standard input
newest_date_tag() {
  sed -n 's|^[0-9a-f]*\trefs/tags/\([0-9]\{8\}\)$|\1|p' | sort | tail -1
}
# note that a server answered, whatever it said
export work
answered() { : > "$work/answered"; }
# show the notice $1 with the text $2 on the desktop, where there is one
notice() {
  if command -v notify-send >/dev/null; then notify-send -a Tuatara "$1" "$2" || true; fi
}
# git as fetch.sh runs it, giving up after a minute
export HTTPS_GIT_SECONDS=60
# one line NAME<TAB>PINNED<TAB>NEWEST for repository $2 pinned at commit $3, or
# nothing when the pin is its newest commit; $4, when given, is the prefix of
# the tags that count (vt-)
check_repository() {
  local name="$1" repository="$2" commit="$3" refs head tag pinned
  if ! refs="$(https_git ls-remote "$repository" 2>/dev/null)"; then
    printf '%s\t%s\t%s\n' "$name" "${commit:0:12}" "(not reachable)"
    return
  fi
  answered
  head="$(awk '$2 == "HEAD" { print $1 }' <<<"$refs")"
  [ "$head" = "$commit" ] && return
  tag="$(newest_tag "${4:-}" <<<"$refs")"
  # the pin by its tag where one names it
  pinned="$(awk -v c="$commit" '$1 == c && $2 ~ /^refs\/tags\// {
    sub(/^refs\/tags\//, "", $2); sub(/\^\{\}$/, "", $2); print $2; exit }' <<<"$refs")"
  printf '%s\t%s\t%s\n' "$name" "${pinned:-${commit:0:12}}" "${head:0:12}${tag:+ (newest tag $tag)}"
}
export -f https_git answered check_repository newest_tag

# the grammars and tree-sitter, eight at a time; one line per repository and commit, several
# grammars of one repository (typescript and tsx) one line
grep -v '^#' "$root/syntax/grammars.tsv" |
  awk -F'\t' 'NF >= 4 && $1 != "tree-sitter-cli" && $3 ~ /^[0-9a-f]{40}$/ && !seen[$2 "\t" $3]++ {
    print $1 "\t" $2 "\t" $3 }' > "$work/grammar-pins"
xargs -P 8 -d '\n' -n 1 bash -c 'IFS=$'"'"'\t'"'"' read -r n r c <<<"$1"; check_repository "$n" "$r" "$c"' _ \
  < "$work/grammar-pins" | sort > "$work/grammars"

# the tree-sitter program: its release, from the address it is fetched from
cli_url="$(awk -F'\t' '$1 == "tree-sitter-cli" { print $2; exit }' "$root/syntax/grammars.tsv")"
cli_pinned="$(sed -n 's|.*/releases/download/\([^/]*\)/.*|\1|p' <<<"$cli_url")"
cli_newest="$(https_git ls-remote --tags https://github.com/tree-sitter/tree-sitter 2>/dev/null | newest_tag || true)"

pin="$root/lisp/terminal/library.pin"
field() { awk -F'\t' -v k="$1" '$1 == k { print $2 }' "$pin"; }
check_repository ghostty "$(field repository)" "$(field commit)" vt- > "$work/ghostty"
zig_pinned="$(field zig)"
zig_newest="$(https_git ls-remote --tags https://codeberg.org/ziglang/zig 2>/dev/null | newest_tag || true)"

# whether commit or tag $2 of GitHub repository $1 holds commit or tag $3:
# true when it does, 1 when it does not, 2 when GitHub did not say
github_holds() {
  case "$(github_api "repos/$1/compare/$3...$2" | python3 -I -c 'import json,sys
try:
    v = json.load(sys.stdin)
    print(v["status"] if isinstance(v, dict) else "", end="")
except Exception:
    pass')" in
    ahead | identical) return 0 ;;
    behind | diverged) return 1 ;;
    *) return 2 ;;
  esac
}
# the JSON arrays on the standard input, one or several one after another, as
# one array; nothing written, and a failure, when there are none or one of
# them is no array
json_arrays() {
  python3 -I -c 'import json,sys
text, found, count, decoder, at = sys.stdin.read(), [], 0, json.JSONDecoder(), 0
try:
    while True:
        while at < len(text) and text[at].isspace():
            at += 1
        if at == len(text):
            break
        value, at = decoder.raw_decode(text, at)
        if not isinstance(value, list):
            raise ValueError
        found += value
        count += 1
    if not count:
        raise ValueError
except Exception:
    sys.exit(1)
print(json.dumps(found))'
}
# every advisory of GitHub repository $1 as one JSON array: by gh's own
# paging, else page after page as each answer's Link names the next;
# nothing written when a page cannot be read
github_advisories() {
  local path="repos/$1/security-advisories?per_page=100" got all='[]' next
  if command -v gh >/dev/null && got="$(timeout 300 gh api --paginate "$path" 2>/dev/null)" &&
     all="$(json_arrays <<<"$got")"; then
    echo "$all"
    return 0
  fi
  all='[]'
  next="https://api.github.com/$path"
  while [ -n "$next" ]; do
    got="$(https_curl --max-time 60 -D "$work/headers" -H 'Accept: application/vnd.github+json' "$next" 2>/dev/null)" ||
      return 1
    all="$(json_arrays <<<"$all $got")" || return 1
    next="$(tr -d '\r' < "$work/headers" | sed -n 's/^[Ll]ink:.*<\([^>]*\)>; rel="next".*/\1/p')"
  done
  echo "$all"
}
# Ghostty's security advisories published since the pinned commit whose fix
# the pin does not hold, a line NAME<TAB>SEVERITY<TAB>FIX<TAB>WHAT for each,
# FIX "not fixed", or "not checked" when GitHub did not say whether the pin
# holds it (the fields' | written as Org's \vert{}); the fix is what the
# advisory names as patched: a commit, or a version by its tag
ghostty_slug="$(field repository | sed -n 's|^https://github.com/\([^/]*/[^/]*\)$|\1|p' | sed 's|\.git$||')"
none_read() { printf '%s\t\t%s\t%s\n' "(none read)" "not checked" "$1" > "$work/advisories"; }
if [ -z "$ghostty_slug" ]; then
  none_read "the repository is not on GitHub"
elif ! pin_date="$(github_api "repos/$ghostty_slug/commits/$(field commit)" | python3 -I -c 'import json,sys
try:
    print(json.load(sys.stdin)["commit"]["committer"]["date"], end="")
except Exception:
    sys.exit(1)')" ||
     ! advisories="$(github_advisories "$ghostty_slug")"; then
  none_read "GitHub did not answer: not reachable, or its hourly limit for asking without a token reached"
else
  answered
  # fields apart by the unit separator, which read does not run together as it does tabs
  python3 -I -c 'import json,re,sys
for advisory in json.load(sys.stdin):
    if (advisory.get("published_at") or "") > sys.argv[1]:
        vulnerabilities = advisory.get("vulnerabilities") or []
        names = sorted({(v.get("package") or {}).get("name") for v in vulnerabilities} - {None, ""})
        patched = [v["patched_versions"] for v in vulnerabilities if v.get("patched_versions")]
        fields = [advisory.get("ghsa_id") or "", advisory.get("severity") or "",
                  ", ".join(names) + ": " + (advisory.get("summary") or ""), " ".join(patched)]
        print("\x1f".join(re.sub("[\t\n\r\x1f]", " ", field).replace("|", "\\vert{}") for field in fields))' \
    "$pin_date" <<<"$advisories" |
    while IFS=$'\x1f' read -r id severity what patched; do
      fixed="not fixed"
      for fix in $(grep -oE '\bv?[0-9]+\.[0-9]+\.[0-9]+\b|\b[0-9a-f]{7,40}\b' <<<"$patched"); do
        [[ "$fix" =~ ^[0-9] && "$fix" == *.* ]] && fix="v$fix"
        if github_holds "$ghostty_slug" "$(field commit)" "$fix"; then fixed=""; break
        elif [ $? = 2 ]; then fixed="not checked"; fi
      done
      [ -z "$fixed" ] || printf '%s\t%s\t%s\t%s\n' "$id" "$severity" "$fixed" "$what"
    done > "$work/advisories"
fi

# the Quicklisp set tools/lisp-archives.sh pins, which a release is built from
ql_pinned="$(sed -n 's|^dist_url=.*/||p' "$root/tools/lisp-archives.sh")"
ql_newest="$(https_get https://beta.quicklisp.org/dist/quicklisp.txt | sed -n 's/^version: //p')"

sbcl_pinned="$("$root/build/tuatara" --version 2>/dev/null | sed -n 's/.* on SBCL \([0-9.]*\).*/\1/p' || true)"
sbcl_newest="$(https_git ls-remote --tags https://github.com/sbcl/sbcl 2>/dev/null |
  sed -n 's|^[0-9a-f]*\trefs/tags/sbcl-\([0-9.]*\)$|\1|p' | sort -V | tail -1 || true)"

sbcl_ci_pinned="$(sed -n 's/^sbcl_version=//p' "$root/tools/ci-setup.sh")"

csvdt_pinned="$(sed -n 's/^csvdt_version=//p' "$root/tools/toolbox-setup.sh")"
csvdt_newest="$(https_git ls-remote --tags https://github.com/Tuatara-Editor/tuatara-csvdt 2>/dev/null |
  newest_tag || true)"

# what tools/appimage.sh builds the AppImage with: appimagetool's release, the
# runtime's (tools/appimage-runtime.sh), the commit of the list of libraries
# left out, and the Ubuntu image, by its digest
appimage_field() { sed -n "s|^$1=||p" "$root/tools/appimage.sh"; }
appimagetool_pinned="$(appimage_field appimagetool_url | sed -n 's|.*/releases/download/\([^/]*\)/.*|\1|p')"
appimagetool_newest="$(https_git ls-remote --tags https://github.com/AppImage/appimagetool \
  2>/dev/null | newest_tag || true)"
runtime_pinned="$(sed -n 's/^runtime_release=//p' "$root/tools/appimage-runtime.sh")"
runtime_newest="$(https_git ls-remote --tags https://github.com/AppImage/type2-runtime \
  2>/dev/null | newest_date_tag || true)"
excludelist_commit="$(appimage_field excludelist_commit)"
check_repository "AppImage exclude list" https://github.com/AppImageCommunity/pkg2appimage \
  "$excludelist_commit" > "$work/excludelist"
# the images packages are made in, each a line as version_line writes
. "$root/tools/containers.sh"
for image in "$ubuntu_image" "$fedora_image" "$arch_image"; do
  pinned="${image##*@sha256:}"
  if ! command -v skopeo >/dev/null; then
    printf '%s\t%s\t%s\n' "${image%@*} image" "${pinned:0:12}" "(skopeo not installed)"
    continue
  fi
  newest="$(timeout 60 skopeo inspect --raw "docker://${image%@*}" 2>/dev/null | sha256sum | cut -d' ' -f1 || true)"
  if [ -z "$newest" ] || [ "$newest" = "$(printf '' | sha256sum | cut -d' ' -f1)" ]; then
    printf '%s\t%s\t%s\n' "${image%@*} image" "${pinned:0:12}" "(not reachable)"
  else
    answered
    [ "$newest" = "$pinned" ] ||
      printf '%s\t%s\t%s\n' "${image%@*} image" "${pinned:0:12}" "${newest:0:12}"
  fi
done > "$work/images"

# one line NAME<TAB>PINNED<TAB>NEWEST when NEWEST is a later version than PINNED
version_line() {
  if [ -z "$3" ]; then
    printf '%s\t%s\t%s\n' "$1" "${2:-?}" "(not reachable)"
    return
  fi
  answered
  if [ "${2#v}" != "${3#v}" ] &&
    [ "$(printf '%s\n%s\n' "${2#v}" "${3#v}" | sort -V | tail -1)" = "${3#v}" ]; then
    printf '%s\t%s\t%s\n' "$1" "${2:-?}" "$3"
  fi
}
# the GitHub Actions the workflows use, a line as version_line writes for
# each pinned to a tag that has moved or has a newer release, or to a commit
# that is not the newest of its branch, as its comment says, after it or on the
# line above
awk 'FNR == 1 { above = "" }
     match($0, /uses: +[^ ]+@[0-9a-f]+/) && $0 !~ /^ *#/ {
       pin = substr($0, RSTART, RLENGTH); own = substr($0, RSTART + RLENGTH)
       sub(/^uses: +/, "", pin)
       if (!sub(/^ +# */, "", own)) own = above
       if (pin ~ /@[0-9a-f]{40}$/) print pin " # " own
     }
     { above = $0; if (!sub(/^ *# */, "", above)) above = "" }' "$root"/.github/workflows/*.yml | sort -u |
  while read -r reference _ comment; do
    slug="${reference%@*}"; commit="${reference#*@}"
    repository="https://github.com/$(cut -d/ -f1,2 <<<"$slug")"
    if [[ "$comment" =~ ^v[0-9]+(\.[0-9]+)*$ ]]; then
      refs="$(https_git ls-remote --tags "$repository" 2>/dev/null || true)"
      at="$(awk -v t="refs/tags/$comment" '$2 == t "^{}" { print $1; found = 1 }
        $2 == t && !found { plain = $1 } END { if (!found) print plain }' <<<"$refs")"
      if [ -z "$refs" ]; then printf '%s\t%s\t%s\n' "action $slug" "$comment" "(not reachable)"
      elif [ -z "$at" ]; then printf '%s\t%s\t%s\n' "action $slug" "$comment (${commit:0:12})" "tag gone"
      elif [ "$at" != "$commit" ]; then
        printf '%s\t%s\t%s\n' "action $slug" "$comment (${commit:0:12})" "tag now at ${at:0:12}"
      fi
      newest="$(newest_tag <<<"$refs")"
      [ -z "$newest" ] || version_line "action $slug" "$comment" "$newest"
    else
      check_repository "action $slug" "$repository" "$commit"
    fi
  done > "$work/actions"

# the day the mirror of the grammars last brought in what is new, told of when it is three weeks past
if ! mirror_date="$(github_api \
       "repos/Tuatara-Editor/tuatara-grammar-mirror/actions/workflows/update.yml/runs?status=success&per_page=1" |
       python3 -I -c 'import json,re,sys
runs = json.load(sys.stdin)["workflow_runs"]
day = runs[0]["updated_at"][:10] if runs else "never"
assert day == "never" or re.fullmatch("[0-9]{4}-[0-9]{2}-[0-9]{2}", day)
print(day)' 2>/dev/null)"; then
  printf '%s\t%s\t%s\n' "grammar mirror" "weekly update" "(not reachable)"
elif [ "$mirror_date" = never ] || [[ "$mirror_date" < "$(date -u -d '21 days ago' +%Y-%m-%d)" ]]; then
  printf '%s\t%s\t%s\n' "grammar mirror" "last updated: $mirror_date" "its weekly update has stopped"
fi > "$work/mirror"

{
  cat "$work/mirror"
  version_line "tree-sitter program" "$cli_pinned" "$cli_newest"
  cat "$work/ghostty"
  version_line zig "$zig_pinned" "$zig_newest"
  version_line quicklisp "$ql_pinned" "$ql_newest"
  version_line sbcl "$sbcl_pinned" "$sbcl_newest"
  version_line "sbcl (CI)" "$sbcl_ci_pinned" "$sbcl_newest"
  version_line "csvdt (toolbox)" "$csvdt_pinned" "$csvdt_newest"
  version_line appimagetool "$appimagetool_pinned" "$appimagetool_newest"
  version_line "AppImage runtime" "$runtime_pinned" "$runtime_newest"
  cat "$work/excludelist"
  cat "$work/images"
  cat "$work/actions"
} > "$work/tools"

# the rows of $1 that tell of something newer or moved, and those of what could
# not be asked, whose third field is in parentheses
told() { awk -F'\t' '$3 !~ /^\(/' "$1"; }
unasked() { awk -F'\t' '$3 ~ /^\(/' "$1"; }
table() { awk -F'\t' '{ printf "|"; for (i = 1; i <= NF; i++) printf " %s |", $i; printf "\n" }' "$1"; }
grammars_newer="$(told "$work/grammars" | wc -l)"
tools_newer="$(told "$work/tools" | wc -l)"
not_asked="$(cat "$work/tools" "$work/grammars" | unasked /dev/stdin | wc -l)"
if [ ! -e "$work/answered" ]; then
  echo "tools/check-updates.sh: no server could be asked, nothing is known of newer versions" \
       "$([ ! -f "$report" ] || echo "(the last report is kept: $report)")" >&2
  # run by the timer, that is said in the journal alone
  if [ -n "$(find "$report" -mtime +20 2>/dev/null)" ]; then
    notice "Tuatara: dependencies not checked" \
      "No server could be asked since $(date -r "$report" '+%Y-%m-%d'). Try tools/check-updates.sh by hand."
  fi
  exit 1
fi
{
  echo "#+title: Newer versions of Tuatara's dependencies"
  echo "#+date: $(date '+%Y-%m-%d %H:%M')"
  echo
  echo "Written by tools/check-updates.sh. Nothing has been changed: a pin is moved"
  echo "by hand, a grammar's only after its rules are checked and"
  echo "tools/fuzz-grammars.sh passes."
  echo
  echo "* Ghostty security advisories the pin does not fix"
  if [ -s "$work/advisories" ]; then
    echo "| name | severity | fix | what |"; echo "|-"; table "$work/advisories"
  else
    echo "None published since the pinned commit, or the pin holds their fixes."
  fi
  echo
  echo "* Libraries and programs"
  if [ "$tools_newer" -gt 0 ]; then
    echo "| name | built with | newest |"; echo "|-"; told "$work/tools" | table /dev/stdin
  elif [ -z "$(unasked "$work/tools")" ]; then
    echo "All are the newest."
  else
    echo "All that could be asked about are the newest."
  fi
  echo
  echo "* Grammars ($grammars_newer of $(wc -l < "$work/grammar-pins") repositories with newer commits)"
  if [ "$grammars_newer" -gt 0 ]; then
    echo "| name | pinned | newest |"; echo "|-"; told "$work/grammars" | table /dev/stdin
  fi
  if [ "$not_asked" -gt 0 ]; then
    echo
    echo "* Could not be asked ($not_asked)"
    echo "| what | pinned | why |"; echo "|-"; cat "$work/tools" "$work/grammars" | unasked /dev/stdin | table /dev/stdin
  fi
} > "$work/report"

# a notice only when the newer versions are not those of the last report, what could not be asked aside
summary() { sed -n '/^\* Could not be asked/q; /^| name |/d; /^| /p' "$1" 2>/dev/null | sha256sum; }
changed=1
[ -f "$report" ] && [ "$(summary "$report")" = "$(summary "$work/report")" ] && changed=0
mkdir -p "$(dirname "$report")"
cp "$work/report" "$report"
advisories_open="$(awk -F'\t' '$3 == "not fixed"' "$work/advisories" | wc -l)"
advisories_unchecked="$(awk -F'\t' '$3 == "not checked"' "$work/advisories" | wc -l)"
message="$tools_newer libraries or programs and $grammars_newer grammars have newer versions"
[ "$advisories_unchecked" -gt 0 ] &&
  message="$advisories_unchecked Ghostty security advisories not checked against the pin; $message"
[ "$advisories_open" -gt 0 ] && message="$advisories_open Ghostty security advisories not fixed in the pin; $message"
[ "$not_asked" -gt 0 ] && message="$message; $not_asked could not be asked"
echo "$message; see $report"
if [ "$changed" = 1 ] && [ $((tools_newer + grammars_newer + advisories_open + advisories_unchecked)) -gt 0 ]; then
  notice "Tuatara: newer dependencies" "$message. See build/bumpcheck.org."
fi
