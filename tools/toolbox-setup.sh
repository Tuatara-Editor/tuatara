#!/usr/bin/env bash
# tools/toolbox-setup.sh --- Create the Tuatara development container on Fedora Atomic and install the toolchain.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# Usage: tools/toolbox-setup.sh        (run from the host; re-run to update)
# The container is named tuatara, or as $TUATARA_CONTAINER says, as tools/inside.sh finds it.
# A new container is of the Fedora release set below. csvdt's RPM is installed
# on x86_64 and aarch64; on another processor it is left out, said so. At the
# end it asks whether to start the weekly check for newer dependencies
# (tools/check-updates.sh --install); the answer is no unless you type y. Like
# every script that starts toolbox, it refuses when the environment is not the
# account's own (tools/inside.sh, own_environment_p).
set -euo pipefail
here="$(dirname "$0")"
. "$here/inside.sh"
. "$here/fetch.sh"
own_environment_p || exit 1
name="${TUATARA_CONTAINER:-tuatara}"
release=45
if ! container_exists "$name"; then
  toolbox --assumeyes create --distro fedora --release "$release" "$name"
fi
# --skip-unavailable: a renamed package must not abort the whole install; the check below reports gaps.
mapfile -t packages < <(sed -e 's/#.*//' -e '/^[[:space:]]*$/d' "$here/fedora-packages.txt")
toolbox run --container "$name" sudo dnf install -y --skip-unavailable "${packages[@]}"

# csvdt, which the csvdt package runs and its tests run for real, is no Fedora package: its own
# release's RPM for this processor, pinned and checked against the SHA-256 the release publishes (SHA256SUMS).
# The version is the one the package's own pin names (:newest in its csvdt.lisp), moved with it;
# tools/check-updates.sh says when a newer csvdt is out.
csvdt_version=1.4.3
processor="$(uname -m)"
case "$processor" in
  x86_64) csvdt_sha256=b7846bf79cefcd965a7b38a5d64f17e4103236463e7ac24d82e648ae302e9160 ;;
  aarch64) csvdt_sha256=e365c63a87a989a49a387caca3d0d1f8c65892922ac368a5b181f15cb42ac720 ;;
  *) csvdt_sha256= ;;
esac
csvdt_rpm="csvdt-$csvdt_version-1.$processor.rpm"
csvdt_url=https://github.com/Tuatara-Editor/tuatara-csvdt/releases/download/$csvdt_version/$csvdt_rpm
csvdt_dir="${XDG_CACHE_HOME:-$HOME/.cache}/tuatara-setup"
if [ -n "$csvdt_sha256" ]; then
  mkdir -p "$csvdt_dir"
  checked_download "$csvdt_url" "$csvdt_dir/$csvdt_rpm" "$csvdt_sha256"
  toolbox run --container "$name" sudo dnf install -y "$csvdt_dir/$csvdt_rpm"
else
  echo "csvdt is not installed: its RPMs are for x86_64 and aarch64, this machine is $processor." >&2
  echo "The csvdt package's tests that run it are skipped until it is installed by hand." >&2
fi

echo "== verification"
toolbox run --container "$name" bash -c '
  printf "sbcl: "; sbcl --version 2>/dev/null || echo MISSING
  # the tree-sitter grammars whose scanners are C++ (YAML, Vue...) need it
  printf "c++: "; if command -v c++ >/dev/null; then c++ --version | head -1; else echo MISSING; fi
  for p in bwrap bsdtar magick pdftoppm weasyprint csvdt readpst 7z soffice wl-copy xclip; do
    printf "%-10s %s\n" "$p" "$(command -v "$p" || echo MISSING)"
  done
  for l in libgtk-4.so.1 libncursesw.so.6 libenchant-2.so.2; do
    printf "%-20s %s\n" "$l" "$(ldconfig -p | grep -q "$l" && echo found || echo MISSING)"
  done'
echo "== weekly check for newer dependencies"
answer=n
question="Check once a week for newer versions of the dependencies (a systemd user timer, on the network)? [y/N] "
if [ -t 0 ]; then read -r -p "$question" answer || answer=n; fi
case "$answer" in
  [yY]*) "$here/check-updates.sh" --install ||
    echo "check-updates.sh --install failed: run it again by hand" ;;
  *) echo "Not started: tools/check-updates.sh --install starts it." ;;
esac
echo "Container '$name' ready. Enter with: toolbox enter $name"
echo "Quicklisp and Zig are not installed by this script: see HACKING.org."
