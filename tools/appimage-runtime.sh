# tools/appimage-runtime.sh --- The runtime at the front of an AppImage, with its licences and sources.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# shellcheck shell=bash
#
# Sourced by tools/appimage.sh, and by the AppImage builds of the engines of
# Tuatara's packages, after tools/fetch.sh (or a file that defines
# checked_download as it does).
#
# The runtime is the small program an AppImage begins with, which mounts the
# rest of the file and starts what is in it. It is one static program, so every
# AppImage carries the libraries linked into it: libfuse, under the GNU Lesser
# General Public License (LGPL), whose text must come with it and whose source,
# with what is needed to link the runtime again, must be offered beside it; and
# squashfuse, zstd, zlib, musl and mimalloc, whose licences ask for their text.
#
# appimage_runtime CACHE PROCESSOR  downloads the runtime for PROCESSOR
# (x86_64 or aarch64) into the directory CACHE and prints its path.
#
# appimage_runtime_address PROCESSOR  prints the address the runtime for
# PROCESSOR is downloaded from and its SHA-256, a tab between them.
#
# appimage_runtime_parts  prints a line for the runtime and each library linked
# into it: name, the address of its source archive and the archive's SHA-256,
# tabs between them: for a manifest of what an AppImage holds.
#
# appimage_runtime_licences CACHE DIRECTORY  makes DIRECTORY the licence texts
# of the runtime and all it holds, with a README naming each: for the inside of
# the AppImage.
#
# appimage_runtime_sources CACHE DIRECTORY  makes DIRECTORY the sources of the
# same, with a README saying how they were built: for the sources published
# beside the AppImage.
#
# To move the runtime: take the runtime_* lines from its release, then the
# versions of libfuse and squashfuse from scripts/common/install-dependencies.sh
# in its source, and those of the rest from the Alpine release its
# scripts/docker/Dockerfile names (strings on the runtime shows zstd's, zlib's
# and libfuse's; strings on its .debug file shows musl's).
runtime_release=20251108
runtime_commit=dd6cebedcbddde9c82f89b011e8e1d40b6e43868
runtime_sha256_x86_64=2fca8b443c92510f1483a883f60061ad09b46b978b2631c807cd873a47ec260d
# the aports commit of Alpine 3.21 on the day the runtime was built, from which its libraries came
runtime_aports_commit=3eefe013233a0474c75a51fdc0ba509d01efeb79
runtime_sha256_aarch64=00cbdfcf917cc6c0ff6d3347d59e0ca1f7f45a6df1a428a0d6d8a78664d87444

# each a line, broken before its address: name, the directory in its archive, the licence files there, SHA-256,
# address. The type2-runtime, squashfuse and mimalloc archives are made by GitHub from a tag or commit, which GitHub
# does not promise to give byte for byte the same; a changed one fails its sum and stops the build.
runtime_parts="\
type2-runtime type2-runtime-$runtime_commit LICENSE f5fec23be76e50e2445ed2d018bac49b367490fc483c62c4637e99ec705d27ba \
https://github.com/AppImage/type2-runtime/archive/$runtime_commit/type2-runtime-$runtime_commit.tar.gz
libfuse fuse-3.15.0 LICENSE,LGPL2.txt 70589cfd5e1cff7ccd6ac91c86c01be340b227285c5e200baa284e401eea2ca0 \
https://github.com/libfuse/libfuse/releases/download/fuse-3.15.0/fuse-3.15.0.tar.xz
squashfuse squashfuse-0.5.2 LICENSE db0238c5981dabbd80ee09ae15387f390091668ca060a7bc38047912491443d3 \
https://github.com/vasi/squashfuse/archive/0.5.2/squashfuse-0.5.2.tar.gz
zstd zstd-1.5.6 LICENSE 8c29e06cf42aacc1eafc4077ae2ec6c6fcb96a626157e0593d5e82a34fd403c1 \
https://github.com/facebook/zstd/releases/download/v1.5.6/zstd-1.5.6.tar.gz
zlib zlib-1.3.1 LICENSE 9a93b2b7dfdac77ceba5a558a580e74667dd6fede4585b91eefb60f03b72df23 \
https://github.com/madler/zlib/releases/download/v1.3.1/zlib-1.3.1.tar.gz
musl musl-1.2.5 COPYRIGHT a9a118bbe84d8764da0ea0d28b3ab3fae8477fc7e4085d90102b8596fc7c75e4 \
https://distfiles.alpinelinux.org/distfiles/v3.21/musl-1.2.5.tar.gz
mimalloc mimalloc-2.1.7 LICENSE 0eed39319f139afde8515010ff59baf24de9e47ea316a315398e8027d198202d \
https://github.com/microsoft/mimalloc/archive/v2.1.7/mimalloc-2.1.7.tar.gz"

appimage_runtime_address() {
  local sum="runtime_sha256_$1"
  if [[ ! "$1" =~ ^(x86_64|aarch64)$ ]] || [ -z "${!sum:-}" ]; then
    echo "no AppImage runtime is pinned for $1" >&2
    return 1
  fi
  printf '%s\t%s\n' "https://github.com/AppImage/type2-runtime/releases/download/$runtime_release/runtime-$1" "${!sum}"
}

appimage_runtime() {
  local address url sum file="$1/runtime-$2"
  address="$(appimage_runtime_address "$2")" || return 1
  IFS=$'\t' read -r url sum <<<"$address"
  checked_download "$url" "$file" "$sum" || return 1
  echo "$file"
}

appimage_runtime_parts() {
  local name sum url
  while read -r name _ _ sum url; do
    printf '%s\t%s\t%s\n' "$name" "$url" "$sum"
  done <<<"$runtime_parts"
}

appimage_runtime_licences() {
  local name directory licences sum url licence
  rm -rf "$2" && mkdir -p "$2" || return 1
  while read -r name directory licences sum url; do
    checked_download "$url" "$1/${url##*/}" "$sum" || return 1
    for licence in ${licences//,/ }; do
      tar -xOf "$1/${url##*/}" "$directory/$licence" > "$2/$name-$licence" || return 1
    done
  done <<<"$runtime_parts"
  cat > "$2/README" <<EOF
The AppImage runtime, the program this AppImage begins with, is type2-runtime
$runtime_release of github.com/AppImage/type2-runtime (MIT). It is linked with:

- libfuse 3.15.0, under the GNU Lesser General Public License, version 2.1
  (libfuse-LGPL2.txt). It may be changed and the runtime linked with it again.
- squashfuse 0.5.2 (BSD), zstd 1.5.6 (BSD), zlib 1.3.1 (zlib's own),
  musl 1.2.5 (MIT) and mimalloc 2.1.7 (MIT).

Their licences are beside this file, and their sources in the library sources
published with the AppImage.
EOF
}

appimage_runtime_sources() {
  local sum url
  rm -rf "$2" && mkdir -p "$2" || return 1
  while read -r _ _ _ sum url; do
    checked_download "$url" "$1/${url##*/}" "$sum" && cp "$1/${url##*/}" "$2/" || return 1
  done <<<"$runtime_parts"
  cat > "$2/README" <<EOF
The sources of the AppImage runtime, type2-runtime $runtime_release, and of the
libraries linked into it. libfuse 3.15.0 is under the GNU Lesser General Public
License, version 2.1; it is built with patches/libfuse/mount.c.diff of the
type2-runtime source. To link the runtime with a libfuse you changed, put yours
in place of the one scripts/common/install-dependencies.sh there downloads and
run scripts/docker/build-with-docker.sh, as its BUILD.md says; then give the
runtime made to appimagetool with --runtime-file.

zstd, zlib, musl and mimalloc came built from Alpine Linux 3.21, as it was on
the day the runtime was built, which puts patches of its own on musl and
mimalloc:
https://gitlab.alpinelinux.org/alpine/aports/-/tree/$runtime_aports_commit
Alpine has mended three faults of musl since, which this runtime does not
have: CVE-2026-6042 (iconv), CVE-2026-40200 (qsort) and CVE-2026-107891
(regcomp). The runtime only mounts the AppImage it begins and starts what is
in it; it is not setuid, and reads no input but that file.
EOF
}
