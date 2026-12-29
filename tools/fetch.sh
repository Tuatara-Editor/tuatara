# tools/fetch.sh --- Download a file and check it before it is used, and find Quicklisp: sourced by the other scripts.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
#
# checked_download URL DEST SHA256  makes DEST the file at URL, taken over
# HTTPS only (a redirect too) and kept only when its SHA-256 is SHA256: when
# DEST is there with that hash nothing is downloaded, and a download that has
# another is removed and said so on the error output, returning 1.
#
# https_curl ARGS...  runs curl quietly, failing on an HTTP error, following
# redirects and retrying, over HTTPS only (a redirect too).
#
# https_get URL  prints what is at URL, taken as https_curl does within a
# minute, or nothing when it cannot be had.
#
# github_api PATH  prints the answer of GitHub's REST API for PATH, read-only:
# by gh when it answers (installed and logged in), else by github_curl; prints
# nothing and returns 1 when neither answers.
#
# github_curl URL ARGS...  prints what GitHub's REST API has at URL, read by
# curl over HTTPS, given ARGS too, with GITHUB_TOKEN when it is set (given to
# curl on its input, never on a command line other accounts can read); returns
# 1 when it does not answer.
#
# https_git ARGS...  runs git taking repositories over HTTPS only, never
# asking for a user name or password (a repository gone or made private
# counts as not fetched), nor running the file monitor, the hooks or the SSH
# command a checkout's own .git may name; a filter or another program its
# settings name is not kept from running. A transfer that stays under a
# kilobyte a second for a minute is given up on; with HTTPS_GIT_SECONDS set,
# git itself is after that many seconds.
#
# quicklisp_setup  prints where Quicklisp's setup.lisp is, as tools/quicklisp.lisp
# finds it: the file QUICKLISP_SETUP names when it is set, else the one in
# ~/quicklisp/ or ~/.local/share/quicklisp/; returns 1, saying so, when it is
# not there.
#
# fetch_commit DIR URL COMMIT [MIRROR]  makes DIR a checkout of the repository at URL
# at COMMIT (40 hexadecimal digits: a branch or tag name, which can move, is
# refused), fetched afresh with https_git unless DIR is one already: a
# repository of its own (not a directory inside another) whose HEAD is that
# commit, however COMMIT names it (a tag object names one). Its files are
# written as the commit holds them, whatever its .gitattributes say: no line
# ends changed, no filter run; and an archive of it (git archive) leaves no
# file out and rewrites none. A fetch that fails, as a host answering 504 for
# a moment, is tried again after each pause of FETCH_PAUSES (seconds, 10 30
# 60 as standard), saying so. With MIRROR, a repository holding copies of
# commits, it is asked first, and URL only when COMMIT cannot be had there: what
# is fetched is the same commit wherever it comes from, as git checks it.
#
# pristine_checkout DIR NAME...  puts the checkout in DIR back to its commit:
# every change and file of its own gone but the files and directories called
# NAME.
#
# shown  copies its input to its output with each control character but the
# line end and the tab made ?, so that text from elsewhere (what a fetched
# program printed) is never taken by the terminal for an escape sequence;
# with --one-line, the line end and the tab too (what a host answered, kept
# to one line).

https_curl() {
  curl -sSfL --proto '=https' --proto-redir '=https' --retry 3 "$@"
}

https_get() {
  https_curl --max-time 60 "$1" 2>/dev/null || true
}

github_api() {
  local answer
  if command -v gh >/dev/null && answer="$(timeout 60 gh api "$1" 2>/dev/null)"; then
    printf '%s\n' "$answer"
    return 0
  fi
  github_curl "https://api.github.com/$1"
}

github_curl() {
  local url="$1"
  shift
  { [ -z "${GITHUB_TOKEN:-}" ] || printf 'header = "Authorization: Bearer %s"\n' "$GITHUB_TOKEN"; } |
    https_curl --max-time 60 --config - -H 'Accept: application/vnd.github+json' "$@" "$url" 2>/dev/null || return 1
}

https_git() {
  # shellcheck disable=SC2086 # the timeout and its seconds are two words, or none
  GIT_TERMINAL_PROMPT=0 ${HTTPS_GIT_SECONDS:+timeout $HTTPS_GIT_SECONDS} \
    git -c protocol.allow=never -c protocol.https.allow=always -c core.fsmonitor=false \
      -c core.hooksPath=/dev/null -c core.sshCommand=false \
      -c http.lowSpeedLimit=1000 -c http.lowSpeedTime=60 "$@"
}

checked_download() {
  if echo "$3  $2" | sha256sum -c --status 2>/dev/null; then return 0; fi
  if ! https_curl --connect-timeout 30 --max-time 1200 \
    -o "$2.part" "$1"; then
    rm -f "$2.part"
    echo "$1 could not be downloaded" >&2
    return 1
  fi
  if ! echo "$3  $2.part" | sha256sum -c --status; then
    rm -f "$2.part"
    echo "$1 is not the file expected: not used" >&2
    return 1
  fi
  mv "$2.part" "$2"
}

fetch_commit() {
  local dir="$1" url="$2" commit="$3" mirror="${4:-}" head from
  local verbatim="* -text -ident -filter -working-tree-encoding -export-ignore -export-subst"
  if [[ ! $commit =~ ^[0-9a-f]{40}$ ]]; then
    echo "$url is pinned at $commit, which is no commit (40 hexadecimal digits): not fetched" >&2
    return 1
  fi
  head="$(https_git -C "$dir" rev-parse -q --verify "HEAD^{commit}" 2>/dev/null || true)"
  if [ -z "$head" ] ||
     [ "$head" != "$(https_git -C "$dir" rev-parse -q --verify "$commit^{commit}" 2>/dev/null || true)" ] ||
     [ "$(https_git -C "$dir" rev-parse --git-dir 2>/dev/null)" != .git ] ||
     [ "$(cat "$dir/.git/info/attributes" 2>/dev/null)" != "$verbatim" ]; then
    local pause
    for pause in ${mirror:+mirror} "" ${FETCH_PAUSES-10 30 60}; do
      from="$url"
      if [ "$pause" = mirror ]; then
        from="$mirror"
      elif [ -n "$pause" ]; then
        echo "$url could not be fetched; trying again in $pause seconds" >&2
        sleep "$pause"
      fi
      rm -rf "$dir" && mkdir -p "$dir/.git/info" &&
        https_git -C "$dir" init -q &&
        echo "$verbatim" > "$dir/.git/info/attributes" &&
        https_git -C "$dir" fetch -q --depth 1 "$from" "$commit" &&
        https_git -C "$dir" checkout -q FETCH_HEAD &&
        return 0
      [ "$pause" != mirror ] || echo "$commit could not be fetched from $mirror; asking $url" >&2
    done
    return 1
  fi
}

pristine_checkout() {
  local dir="$1" name excepted=()
  shift
  for name in "$@"; do excepted+=(-e "$name"); done
  https_git -C "$dir" checkout -q -- . && https_git -C "$dir" clean -q -fdx ${excepted[@]+"${excepted[@]}"}
}

shown() {
  # a control of the C1 range, in UTF-8 the octets C2 80 to C2 9F, is taken for one by some terminals
  if [ "${1:-}" = --one-line ]; then
    LC_ALL=C tr '\000-\037\177' '?' | LC_ALL=C sed 's/\xc2[\x80-\x9f]/?/g'
  else
    LC_ALL=C tr '\000-\010\013-\037\177' '?' | LC_ALL=C sed 's/\xc2[\x80-\x9f]/?/g'
  fi
}

quicklisp_setup() {
  local setup
  if [ -n "${QUICKLISP_SETUP:-}" ]; then
    if [ -f "$QUICKLISP_SETUP" ]; then echo "$QUICKLISP_SETUP"; return 0; fi
    echo "tools/${0##*/}: QUICKLISP_SETUP names $QUICKLISP_SETUP, which is not there" >&2
    return 1
  fi
  for setup in "$HOME/quicklisp/setup.lisp" "$HOME/.local/share/quicklisp/setup.lisp"; do
    if [ -f "$setup" ]; then echo "$setup"; return 0; fi
  done
  echo "tools/${0##*/}: Quicklisp is not installed: see HACKING.org" >&2
  return 1
}
