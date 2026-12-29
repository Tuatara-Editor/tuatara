# tools/inside.sh --- Run a command where Tuatara is built, say when build/tuatara is to be built again, and find
# this machine's names in a program: sourced by the other scripts.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
#
# inside COMMAND...  runs COMMAND in the toolbox container named by
# $TUATARA_CONTAINER (tuatara by default, made by tools/toolbox-setup.sh) when
# that container exists and this is not already inside a container; else here,
# with SBCL, the C compilers and the libraries installed on this system. When
# it runs here and the program COMMAND runs (after env and its NAME=VALUE
# words) is not installed, it says so and where to find what is needed, and
# returns 127, as the shell does. It refuses, before toolbox is asked anything,
# when the environment is not the account's own (OWN_ENVIRONMENT_P).
inside() {
  local name="${TUATARA_CONTAINER:-tuatara}"
  local outside=0
  if [ ! -e /run/.containerenv ] && command -v toolbox >/dev/null; then
    own_environment_p || return 1
    outside=1
  fi
  if [ "$outside" = 1 ] && container_exists "$name"; then
    toolbox run --container "$name" "$@"
  else
    local program word
    for word in "$@"; do
      case "$word" in
        env|*=*) ;;
        *) program="$word"; break ;;
      esac
    done
    if [ -n "${program:-}" ] && ! command -v "$program" >/dev/null; then
      echo "No $program on this system, and no toolbox called $name to run it in." >&2
      echo "Install what Tuatara's HACKING.org lists under \"What you need\" (SBCL, Quicklisp," >&2
      echo "a C compiler, git and make), or on Fedora Atomic make the toolbox with" >&2
      echo "tools/toolbox-setup.sh." >&2
      return 127
    fi
    "$@"
  fi
}
# private_directory DIR: make DIR for this account alone when it is not
# there; true when it is a directory, no link, owned by this account and of
# mode 700, else false, saying so. A directory in a place others may write in
# (/var/tmp) can be made first by another account, or be a link it set.
private_directory() {
  [ -e "$1" ] || [ -L "${1%/}" ] || mkdir -m 700 -p "$1"
  if [ -L "${1%/}" ] || [ ! -d "$1" ] || [ ! -O "$1" ] || [ "$(stat -c %a "$1")" != 700 ]; then
    echo "$1 is not a directory of mode 700 owned by this account" >&2
    return 1
  fi
}
# container_exists NAME: true when toolbox has a container called NAME, the
# name taken as it is written. Ask only once OWN_ENVIRONMENT_P agrees.
container_exists() {
  toolbox list --containers 2>/dev/null | awk -v n="$1" 'NR > 1 && $2 == n { found = 1 } END { exit !found }'
}
# own_environment_p: true when podman would find this account's own containers:
# HOME is the account's home, XDG_RUNTIME_DIR is set, XDG_DATA_HOME and
# XDG_CONFIG_HOME are unset or the account's own, and no CONTAINERS_ variable
# is set. Else false,
# saying each thing that differs: with another HOME or data directory podman
# moves to a new pause process, and every container started before can no
# longer be entered until it is restarted. Set a fenced HOME or XDG_* directory
# inside the container instead (toolbox run --container NAME env HOME=... COMMAND).
own_environment_p() {
  local home why=""
  home="$(getent passwd "$(id -un)" | cut -d: -f6)"
  if [ "$(realpath -m "${HOME:-/}")" != "$(realpath -m "$home")" ]; then
    why="${why:+$why; }HOME is ${HOME:-not set}, not $home"
  fi
  [ -n "${XDG_RUNTIME_DIR:-}" ] || why="${why:+$why; }XDG_RUNTIME_DIR is not set"
  if [ -n "${XDG_DATA_HOME:-}" ] &&
     [ "$(realpath -m "$XDG_DATA_HOME")" != "$(realpath -m "$home/.local/share")" ]; then
    why="${why:+$why; }XDG_DATA_HOME is $XDG_DATA_HOME"
  fi
  if [ -n "${XDG_CONFIG_HOME:-}" ] &&
     [ "$(realpath -m "$XDG_CONFIG_HOME")" != "$(realpath -m "$home/.config")" ]; then
    why="${why:+$why; }XDG_CONFIG_HOME is $XDG_CONFIG_HOME"
  fi
  if [ -n "$(compgen -e CONTAINERS_)" ]; then why="${why:+$why; }a CONTAINERS_ variable is set"; fi
  [ -z "$why" ] && return 0
  echo "Not starting toolbox: $why. Podman would lose its containers for the whole machine." >&2
  echo "Fence inside the container: toolbox run --container NAME env HOME=... COMMAND." >&2
  return 1
}
# image_stale ROOT: true when ROOT/build/tuatara is not there, or older than a
# source it is made from: tuatara.asd, the Lisp, C and pins of src/, lisp/ and
# frontends/, the two files that make the image (tools/build-image.lisp and
# .sh), and every file of syntax/ (the grammars' list, patches, rules
# and syntax.c) and of data/ (what the program puts into itself when it is
# built: the starter init file, templates, snippets, the stylesheet)
image_stale() {
  local image="$1/build/tuatara"
  [ ! -x "$image" ] ||
    [ -n "$(find "$1/tuatara.asd" "$1/src" "$1/lisp" "$1/frontends" -newer "$image" \
              \( -name '*.lisp' -o -name '*.asd' -o -name '*.c' -o -name '*.pin' -o \
                 -name '*.patch' \) -print -quit)" ] ||
    [ -n "$(find "$1/syntax" "$1/data" "$1/tools/build-image.lisp" "$1/tools/build-image.sh" -type f -newer "$image" \
              -print -quit)" ]
}
# found_name_in_files NAME PATTERN GREP-OPTION...: true, and where on the error output, when a line of the files in
# readable, a list the caller has, holds PATTERN, which stands for NAME, as grep given the options looks for it, or
# when one cannot be read
found_name_in_files() {
  local name="$1" pattern="$2" file count line lines status found=1
  shift 2
  # FILE:COUNT for each file, from as many greps as the system's limit on a command line needs (no name is
  # missed for a colon in a file's name: the count is after the last one); a grep that fails, as one that
  # could not be started would, is a file that cannot be read
  status=0
  lines="$(printf '%s\0' "${readable[@]}" |
           xargs -0 -r sh -c 'grep -a -c -H "$@"; [ $? -le 1 ]' sh "$@" -- "$pattern")" || status=$?
  if [ "$status" != 0 ]; then
    echo "the files could not all be read to look for $name" >&2; found=0
  fi
  while IFS= read -r line; do
    [ -n "$line" ] || continue
    file="${line%:*}"; count="${line##*:}"
    [ "$count" != 0 ] || continue
    echo "$file names $name on $count lines, at:" >&2
    grep -a -o -b "$@" -- "$pattern" "$file" | head -n 10 | while IFS=: read -r at _; do
      echo "  $at: $(dd if="$file" bs=1 skip=$((at > 40 ? at - 40 : 0)) count=120 status=none |
                     tr -c '[:print:]' '.')" >&2
    done
    found=0
  done <<<"$lines"
  return $found
}
# names_this_machine FILE...: true, and where (the lines, and the octet each is
# found at with the text around it), when a FILE names this machine's home directory ($HOME,
# or the directory it leads to), the account's name ($USER) or the machine's
# host name, or cannot be read; false when none of them names any. Each name is
# looked for in all the FILEs at once (however many there are). A host name is
# looked for as a whole word (a host called kiwi-box is not found in
# "kiwi-boxes"). One of letters alone may be a word of any text (a host called
# program, in a licence's "a new program"), so it is looked for only where a
# machine writes a host name: after @ (annt@program) or // (//program/), or
# before a colon (program:work, as ssh and scp take it). Names under three
# characters, and localhost, are not looked for.
names_this_machine() {
  local home real user name found=1 match pattern file readable=() looked=" "
  [ $# -gt 0 ] || return 1
  home="${HOME%/}"; real="$(realpath -m "$home")"; user="${USER:-$(id -un)}"
  for file in "$@"; do
    if [ -r "$file" ]; then
      readable+=("$file")
    else
      echo "$file cannot be read to look for this machine's names" >&2; found=0
    fi
  done
  [ "${#readable[@]}" -gt 0 ] || return "$found"
  for name in "$home" "$real" "$user" "$(hostname 2>/dev/null)" "$(hostname -f 2>/dev/null)"; do
    [ "${#name}" -ge 3 ] && [ "$name" != localhost ] || continue
    # the same name twice (the home directory and where it leads, a host name and its full one) is looked for once
    case "$looked" in *" $name "*) continue ;; esac
    looked="$looked$name "
    match=(-F); pattern="$name"
    if [ "$name" != "$home" ] && [ "$name" != "$real" ] && [ "$name" != "$user" ]; then
      match=(-F -w)
      if [[ "$name" =~ ^[[:alpha:]]+$ ]]; then
        match=(-E); pattern="(@|//)$name([^[:alnum:]_]|\$)|(^|[^[:alnum:]_.-])$name:"
      fi
    fi
    found_name_in_files "$name" "$pattern" "${match[@]}" && found=0
    # the home directory and the account again as SBCL keeps text not of its base characters, 32 bits to each
    if [ "$name" = "$home" ] || [ "$name" = "$real" ] || [ "$name" = "$user" ]; then
      pattern="$(printf %s "$name" | iconv -t UTF-32LE | od -An -v -tx1 | tr -d '\n' | sed 's/ /\\x/g')"
      LC_ALL=C found_name_in_files "$name" "$pattern" -P && found=0
    fi
  done
  return $found
}
# needed_library ARGUMENT...: the library the host must have for Tuatara to run there when started with the
# ARGUMENTs: ncurses for the terminal, GTK 4 with --gui (loaded only when the window opens, so that no check of the
# program's own libraries shows it is missing)
needed_library() {
  local argument library=libncursesw.so.6
  for argument in "$@"; do
    if [ "$argument" = --gui ]; then library=libgtk-4.so.1; fi
  done
  echo "$library"
}
# stamp_of FILE...: 16 hexadecimal digits that change with the contents of the FILEs, taken in the order given,
# and with the SBCL version of the toolbox; nothing, and false, when a FILE cannot be read
stamp_of() {
  local stamp
  stamp="$({ cat -- "$@" && inside sbcl --version; } | sha256sum | cut -c1-16; exit "${PIPESTATUS[0]}")" || return 1
  echo "$stamp"
}
# tuatara_version ROOT: the version tuatara.asd of the tree ROOT gives, as
# its :version line has it
tuatara_version() {
  sed -n 's/^ *:version "\(.*\)"$/\1/p' "$1/tuatara.asd" | head -n 1
}
# in_tree [NAME=VALUE...] SYSTEMS FORM...  run inside, in the current
# directory's tree and no other one Quicklisp or ASDF knows of, an SBCL with
# the Lisp expression SYSTEMS (a system's name, or a list of them) loaded, then
# each FORM evaluated in turn. tools/fence.lisp is loaded, not called: a FORM
# that runs the editor calls (tuatara.fence:fence-person-data nil) first, and
# the tests fence themselves as they load. Ends with exit 1 and no form run
# when the tuatara system loaded is not of this tree. The NAME=VALUE words are
# put in the environment of the Lisp: a path reaches a FORM that way, read by
# tuatara.this-tree:environment-directory, never written into its text. The
# compiled files go to ~/.cache/tuatara-tools, never the cache the editor and
# the developer's own Lisp sessions use, unless a NAME=VALUE word gives
# XDG_CACHE_HOME.
in_tree() {
  local environment=() args=() form cached=0
  while [[ "${1:-}" == [A-Z_]*=* ]]; do
    [[ "$1" == XDG_CACHE_HOME=* ]] && cached=1
    environment+=("$1"); shift
  done
  [ "$cached" = 1 ] || environment+=("XDG_CACHE_HOME=$HOME/.cache/tuatara-tools")
  local systems="$1"
  shift
  for form in "$@"; do args+=(--eval "$form"); done
  inside env ${environment[@]+"${environment[@]}"} sbcl --dynamic-space-size 4GB --non-interactive \
    --load tools/this-tree.lisp \
    --eval "(tuatara.this-tree:load-this-tree $systems)" \
    --load tools/fence.lisp \
    ${args[@]+"${args[@]}"}
}
