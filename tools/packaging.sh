#!/usr/bin/env bash
# tools/packaging.sh --- Fedora, Ubuntu and Arch packages made in their pinned systems: sourced by the scripts.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
#
# What every script that makes distribution packages does alike, Tuatara's
# tools/distro-packages.sh and those of the packages with a program of their
# own: each gives its name, the staged files, the summary, the dependencies
# and its check, and these functions do the rest, in containers of the
# images tools/containers.sh pins (sourced here). They work on the
# variables the script sets:
#   out      the directory the packages are written to
#   stage    the directory holding the files as they are installed, from /
#   systems  the systems to make packages for: fedora, ubuntu, arch, and
#            opensuse, which takes Fedora's package
#   rpm_file, deb_file, arch_file  the name of each system's package file
#   packager the one who made the packages, "Name <address>"
# and packaging_machine sets processor (x86_64 or aarch64) and
# deb_processor (amd64 or arm64), the processor as Ubuntu names it.
#
# packaging_machine SCRIPT  sets processor and deb_processor for this
# machine, and systems to all four when the script was given none (Fedora and
# Ubuntu on aarch64: Arch has no system of its own for it, Arch Linux ARM
# being another project, and on openSUSE it is not tried yet, so it is taken
# only when named); it stops, naming SCRIPT, on another processor or when Arch
# is asked for on aarch64.
#
# package_file SYSTEM  says the name of SYSTEM's package file.
#
# package_rpm NAME  makes Fedora's package NAME from the spec on standard
# input, after a preamble that leaves the staged files as they are (no
# debug package, no stripping), with rpmbuild in the container
# NAME-package-fedora. The spec's %install copies /tmp/package/root.
#
# package_deb NAME NOTE  makes Ubuntu's package NAME from the control file
# on standard input, with dpkg-deb in the container NAME-package-ubuntu; its
# copyright file is the staged /usr/share/licenses/NAME/LICENSE followed by
# the words NOTE.
#
# package_arch NAME  makes Arch's package NAME from the PKGBUILD fields on
# standard input, to which no stripping and a package() that copies the
# staged files are added, with makepkg in the container NAME-package-arch.
#
# check_package NAME SYSTEM IMAGE INSTALL CHECK  installs SYSTEM's package
# in a new container of IMAGE for this processor, by the shell command
# INSTALL, to which the package is /tmp/package/FILE, then runs the shell
# command CHECK there; the container is removed whether it passes or not,
# and a failure stops the script. The container is made with podman's masks
# over /proc lifted and no SELinux label, /sys still masked and seccomp kept
# (HACKING.org), so that a program shut in by bubblewrap runs there too.
#
# Each of package_rpm, package_deb and package_arch returns 1 at the first
# step that fails, podman not asked anything more.
#
# packaging_run CHECK  calls the script's function for each package the
# systems take (fedora, also for opensuse, ubuntu, arch) once, which makes
# it, stopping the script when one fails, removes the staged files, then,
# when CHECK is not empty, calls the script's check_packages, and says the
# path of each package made.
. "$(dirname "${BASH_SOURCE[0]}")/containers.sh"

packaging_machine() {
  local script="$1"
  processor="$(uname -m)"
  case "$processor" in
    x86_64) deb_processor=amd64 ;;
    aarch64) deb_processor=arm64 ;;
    *) echo "$script: no packages are made for $processor" >&2; exit 1 ;;
  esac
  if [ ${#systems[@]} -eq 0 ]; then
    systems=(fedora ubuntu)
    [ "$processor" = aarch64 ] || systems+=(opensuse arch)
  elif [ "$processor" = aarch64 ] && [[ " ${systems[*]} " = *" arch "* ]]; then
    echo "$script: Arch has no aarch64 system to make a package for" >&2
    exit 1
  fi
}

# $1 a system: the one whose package it takes, itself but for openSUSE, which installs Fedora's
package_maker() {
  case "$1" in
    opensuse) echo fedora ;;
    *) echo "$1" ;;
  esac
}

package_file() {
  case "$(package_maker "$1")" in
    fedora) echo "$rpm_file" ;;
    ubuntu) echo "$deb_file" ;;
    arch) echo "$arch_file" ;;
  esac
}

# $1 a container: the staged files copied to /tmp/package/root there, what was in /tmp/package taken away
put_stage() {
  podman exec "$1" rm -rf /tmp/package &&
  podman exec "$1" mkdir -p /tmp/package &&
  podman cp "$stage/." "$1:/tmp/package/root"
}

package_rpm() {
  local name="$1" container="$1-package-fedora"
  local text
  text="$(cat)"
  pinned_container "$container" "$fedora_image" 'dnf -y -q install rpm-build >/dev/null' || return 1
  refresh_container "$container" 'dnf -y -q upgrade --refresh >/dev/null' || return 1
  put_stage "$container" || return 1
  { printf '%s\n' '%global debug_package %{nil}' '%global __os_install_post %{nil}' '%global _build_id_links none'
    printf '%s\n' "$text"; } | podman exec -i "$container" sh -c 'cat > "/tmp/package/$1.spec"' _ "$name" || return 1
  podman exec "$container" rpmbuild -bb --quiet --define "_topdir /tmp/package/rpm" "/tmp/package/$name.spec" ||
    return 1
  rm -f "$out/$name"-*.rpm
  podman cp "$container:/tmp/package/rpm/RPMS/$processor/$rpm_file" "$out/"
}

package_deb() {
  local name="$1" note="$2" container="$1-package-ubuntu" deb=/tmp/package/root
  local text
  text="$(cat)"
  pinned_container "$container" "$ubuntu_image" 'true' || return 1
  refresh_container "$container" \
    'apt-get update -qq && DEBIAN_FRONTEND=noninteractive apt-get upgrade -y -qq >/dev/null' || return 1
  put_stage "$container" || return 1
  # the note on standard input, whatever it holds
  podman exec -i "$container" sh -c 'mkdir -p "$1/DEBIAN" "$1/usr/share/doc/$2" &&
    { cat "$1/usr/share/licenses/$2/LICENSE"; echo; cat; } > "$1/usr/share/doc/$2/copyright"' _ "$deb" "$name" \
    <<<"$note" || return 1
  podman exec -i "$container" sh -c 'cat > "$1/DEBIAN/control"' _ "$deb" <<<"$text" || return 1
  podman exec "$container" dpkg-deb --root-owner-group -Zzstd --build "$deb" "/tmp/package/$deb_file" >/dev/null ||
    return 1
  rm -f "$out/$name"_*.deb
  podman cp "$container:/tmp/package/$deb_file" "$out/"
}

package_arch() {
  local name="$1" container="$1-package-arch"
  local text
  text="$(cat)"
  pinned_container "$container" "$arch_image" 'pacman -Syu --noconfirm --needed -q fakeroot >/dev/null &&
    useradd --create-home packager' || return 1
  refresh_container "$container" 'pacman -Syu --noconfirm -q >/dev/null' || return 1
  put_stage "$container" || return 1
  { printf '%s\n' "$text"
    # shellcheck disable=SC2016  # $startdir and $pkgdir are makepkg's
    printf '%s\n' "options=('!strip' '!debug')" '' 'package() {' '  cp -a "$startdir/root/." "$pkgdir/"' '}'
  } | podman exec -i "$container" sh -c 'cat > /tmp/package/PKGBUILD' || return 1
  podman exec "$container" chown -R packager /tmp/package || return 1
  podman exec --user packager --workdir /tmp/package --env PACKAGER="$packager" "$container" \
    makepkg --nodeps --noconfirm >/dev/null || return 1
  rm -f "$out/$name"-*.pkg.tar.zst
  podman cp "$container:/tmp/package/$arch_file" "$out/"
}

check_package() {
  local name="$1" system="$2" image="$3" install="$4" check="$5" container="$1-check-$2" file status=0
  file=$(package_file "$system")
  own_environment_p || exit 1
  podman rm -f -t 0 "$container" >/dev/null 2>&1 || true
  podman run -d --name "$container" --arch "$deb_processor" --security-opt 'unmask=/proc/*' \
    --security-opt label=disable "$image" sleep infinity >/dev/null
  podman exec "$container" mkdir -p /tmp/package &&
  podman cp "$out/$file" "$container:/tmp/package/$file" &&
  podman exec "$container" sh -c "$install" >/dev/null &&
  podman exec "$container" sh -c "$check" || status=$?
  podman rm -f -t 0 "$container" >/dev/null
  if [ "$status" -ne 0 ]; then
    echo "$system: $file failed its check" >&2
    exit 1
  fi
  echo "$system: $file installs and runs"
}

packaging_run() {
  local system maker made=()
  for system in "${systems[@]}"; do
    maker="$(package_maker "$system")"
    [[ " ${made[*]} " != *" $maker "* ]] || continue
    "$maker" || { echo "$maker: no package was made" >&2; exit 1; }
    made+=("$maker")
  done
  rm -rf "$stage"
  [ -z "$1" ] || check_packages
  for system in "${made[@]}"; do
    echo "$out/$(package_file "$system")"
  done
}
