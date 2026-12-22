#!/usr/bin/env bash
# tools/ci-setup.sh --- Install what a release is built with, or what the test suite runs with, on a new machine.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# For .github/workflows/release.yml and tests.yml, on GitHub's machines, x86_64
# or aarch64; on your own, see HACKING.org instead.
# Without an option it sets up a new Ubuntu 24.04 machine for a release.
# It installs, each pinned and checked by its SHA-256 before it is used:
#   - SBCL, built from its release's source as sbcl.org links it (SourceForge),
#     in /usr/local; sbcl.org has no Linux binary of it for aarch64, so both
#     processors build it the same way. The build is started by Ubuntu's own
#     SBCL, from the machine's archive, which is removed afterwards;
#   - Zig for this processor, which builds the terminal library, in /opt/zig
#     (on $GITHUB_PATH).
# The release makes its own Quicklisp (tools/release.sh).
# Everything comes over HTTPS. Then bubblewrap (bwrap), which the grammars'
# build shuts each grammar.js in with, from the machine's own Ubuntu archive,
# checked by apt against its signed index; its version goes in the log. Ubuntu
# 24.04 lets a program make a user namespace only when an AppArmor profile
# allows it, so Ubuntu's own profile for bwrap (bwrap-userns-restrict, taken
# out of its apparmor-profiles package, nothing else of it installed) is
# loaded: bwrap alone may, the programs it starts may not, and the rule stays
# as it is for everything else.
# bwrap is then tried once, and a bwrap that cannot shut a program in stops it
# here.
# With --tests it sets up a new Ubuntu 24.04 machine to run the test suite as
# a developer does: Zig as above, and toolbox, for tools/toolbox-setup.sh to
# make the development container with, from the machine's Ubuntu archive. The
# account's own systemd is started, which the sandbox's limits are kept by,
# and its XDG_RUNTIME_DIR and session bus go in $GITHUB_ENV. Ubuntu's rule
# that a user namespace gets its powers only by an AppArmor profile is turned
# off: no profile can name the programs in the container, and the machine is
# thrown away after the run.
# Usage: tools/ci-setup.sh [--tests]
set -euo pipefail
tests=0
case "${1:-}" in
  '') ;;
  --tests) tests=1 ;;
  *) echo "Usage: tools/ci-setup.sh [--tests]" >&2; exit 2 ;;
esac
root="$(cd "$(dirname "$0")/.." && pwd)"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

processor="$(uname -m)"
# SBCL's release manager signs the SHA-256 of each release's unpacked source,
# sbcl-VERSION-source.tar, in sbcl-VERSION-crhodes.asc beside it (key D683 9CA0
# A67F 74D9 DFB7 0922 EBD5 95A9 100D 63CD): a new version's archive is held to
# that by tools/sbcl-signature.sh, run after its sum goes in here
sbcl_version=2.6.11
sbcl_url=https://downloads.sourceforge.net/project/sbcl/sbcl/$sbcl_version/sbcl-$sbcl_version-source.tar.bz2
sbcl_sha256=198009fd584aa45e4a580d3f73957d50f549c4e9d98f51b08709d407ebbe634f
# the day of that release (2026-11-29, as sbcl.org's news gives it): SBCL's build
# ID then names it, not the machine, the account and the time it was built at,
# which the saved program would carry
sbcl_day=1795910400
# the version is the one lisp/terminal/library.pin names
zig_version="$(sed -n 's/^zig[[:space:]]*//p' "$root/lisp/terminal/library.pin")"
zig_url="https://ziglang.org/download/$zig_version/zig-$processor-linux-$zig_version.tar.xz"
case "$processor" in
  x86_64) zig_sha256=3581863e3cbcfd0fce0efc682ce7e9e93da96668a977791d356a26d2a7e9b17a ;;
  aarch64) zig_sha256=a1546d5646eb184437918d6635ca6b762a0e889eac09cef720ee7a1ed3fe7795 ;;
  *) echo "tools/ci-setup.sh: no release is built on $processor" >&2; exit 1 ;;
esac

. "$root/tools/fetch.sh"
fetch() { checked_download "$@" || exit 1; }

as_root() { if [ "$(id -u)" = 0 ]; then "$@"; else sudo "$@"; fi; }

if [ "$tests" = 1 ]; then
  echo "== toolbox"
  as_root apt-get update -qq
  as_root env DEBIAN_FRONTEND=noninteractive apt-get install -y -qq podman-toolbox >/dev/null
  toolbox --version
  restrict=/proc/sys/kernel/apparmor_restrict_unprivileged_userns
  if [ "$(cat "$restrict" 2>/dev/null || echo 0)" = 1 ]; then echo 0 | as_root tee "$restrict" >/dev/null; fi
  as_root loginctl enable-linger "$(id -un)"
  runtime="/run/user/$(id -u)"
  for _ in $(seq 60); do [ -S "$runtime/bus" ] && break; sleep 1; done
  [ -S "$runtime/bus" ] || { echo "the account's systemd did not start" >&2; exit 1; }
  if [ -n "${GITHUB_ENV:-}" ]; then
    printf 'XDG_RUNTIME_DIR=%s\nDBUS_SESSION_BUS_ADDRESS=unix:path=%s/bus\n' "$runtime" "$runtime" >> "$GITHUB_ENV"
  fi
else
  echo "== SBCL"
  fetch "$sbcl_url" "$work/sbcl.tar.bz2" "$sbcl_sha256"
  tar -xjf "$work/sbcl.tar.bz2" -C "$work"
  as_root apt-get update -qq
  as_root env DEBIAN_FRONTEND=noninteractive apt-get install -y -qq sbcl >/dev/null
  echo "built by Ubuntu's sbcl $(dpkg-query -W -f='${Version}' sbcl)"
  (cd "$work/sbcl-$sbcl_version" &&
    SOURCE_DATE_EPOCH="$sbcl_day" sh make.sh --prefix=/usr/local >"$work/sbcl-build.log" 2>&1) ||
    { tail -40 "$work/sbcl-build.log" >&2; exit 1; }
  as_root env DEBIAN_FRONTEND=noninteractive apt-get purge -y -qq sbcl >/dev/null
  (cd "$work/sbcl-$sbcl_version" && as_root env INSTALL_ROOT=/usr/local sh install.sh >/dev/null)
  hash -r
  sbcl --version
fi

echo "== Zig"
fetch "$zig_url" "$work/zig.tar.xz" "$zig_sha256"
as_root mkdir -p /opt/zig
as_root tar -xJf "$work/zig.tar.xz" -C /opt/zig --strip-components=1
[ -n "${GITHUB_PATH:-}" ] && echo /opt/zig >> "$GITHUB_PATH"
/opt/zig/zig version

if [ "$tests" = 1 ]; then exit 0; fi

echo "== bubblewrap"
as_root env DEBIAN_FRONTEND=noninteractive apt-get install -y -qq bubblewrap >/dev/null
if [ "$(cat /proc/sys/kernel/apparmor_restrict_unprivileged_userns 2>/dev/null || echo 0)" = 1 ]; then
  profile=usr/share/apparmor/extra-profiles/bwrap-userns-restrict
  (cd "$work" && apt-get download -qq apparmor-profiles)
  dpkg-deb --fsys-tarfile "$work"/apparmor-profiles_*.deb | tar -x -C "$work" "./$profile"
  as_root apparmor_parser -r "$work/$profile"
fi
bwrap --unshare-all --die-with-parent --clearenv --proc /proc --dev /dev --ro-bind /usr /usr \
  --symlink usr/lib64 /lib64 --symlink usr/lib /lib --symlink usr/bin /bin -- /usr/bin/true ||
  { echo "bwrap cannot shut a program in on this machine" >&2; exit 1; }
echo "bubblewrap $(dpkg-query -W -f='${Version}' bubblewrap)"
