# tools/containers.sh --- The pinned systems Tuatara is packaged in: sourced by the other scripts.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
#
# The podman images tools/appimage.sh and tools/distro-packages.sh work in,
# each pinned by its digest (tools/check-updates.sh says when a newer one is
# out): Ubuntu 26.04 for the AppImage and the Ubuntu package, Fedora 44 and Arch
# for theirs, and openSUSE Tumbleweed, where Fedora's package is installed too.
#
# pinned_container NAME IMAGE SETUP  starts the container NAME, kept from one
# run to the next, first making it from IMAGE and running the shell command
# SETUP in it when there is none, or when the one there was made from another
# image or for another processor; a container whose SETUP failed is not kept.
# The image is this machine's processor's (podman's --arch): a digest names a
# list of images, one a processor, and podman otherwise takes whichever copy
# its store holds, an arm64 one run under emulation on x86_64. It returns 1, with
# podman not asked anything, when the environment is not the account's own
# (tools/inside.sh, own_environment_p): podman would move to a new pause
# process and lose the containers running. Every podman command of the scripts
# that source this file comes after it.
#
# refresh_container NAME COMMAND  runs the shell command COMMAND (the system's
# package update and upgrade) in the started container NAME, so that every
# build works with the packages' current versions, not those of the day the
# container was made; the image stays the pinned one, and what the build then
# takes from the container is recorded (tools/appimage.sh's manifest).
ubuntu_digest=sha256:a8417def3fc37c2d8cf513fe69ef871d415a45a27847779fae461c5047710edd
fedora_digest=sha256:ec3e1c1d904bd7493182ad0467cc017c1108a4c97f254c3cd8a88eeff9526057
arch_digest=sha256:2ae190ae22928877ca9c8c3b6f4843db3462597fea2c376958402e05715f731c
opensuse_digest=sha256:7086bb4ab6d0db09acf9daf087fad1d866d85d91cf787a92de111d7ccd4d7e23
ubuntu_image=docker.io/library/ubuntu:26.04@$ubuntu_digest
fedora_image=registry.fedoraproject.org/fedora:44@$fedora_digest
arch_image=docker.io/library/archlinux:latest@$arch_digest
opensuse_image=registry.opensuse.org/opensuse/tumbleweed:latest@$opensuse_digest
. "$(dirname "${BASH_SOURCE[0]}")/inside.sh"

pinned_container() {
  local name="$1" image="$2" setup="$3" processor
  case "$(uname -m)" in
    x86_64) processor=amd64 ;;
    aarch64) processor=arm64 ;;
    *) processor="$(uname -m)" ;;
  esac
  own_environment_p || return 1
  if podman container exists "$name" &&
     [ "$(podman container inspect \
           -f '{{index .Config.Labels "tuatara.image"}} {{index .Config.Labels "tuatara.arch"}}' "$name")" != \
       "$image $processor" ]; then
    podman rm -f "$name" >/dev/null
  fi
  if ! podman container exists "$name"; then
    podman run -d --name "$name" --arch "$processor" --label "tuatara.image=$image" --label "tuatara.arch=$processor" \
      "$image" sleep infinity >/dev/null
    if ! podman exec "$name" sh -c "$setup"; then
      podman rm -f "$name" >/dev/null
      echo "$name could not be set up from $image" >&2
      return 1
    fi
  fi
  podman start "$name" >/dev/null
}

refresh_container() {
  local name="$1" command="$2"
  if ! podman exec "$name" sh -c "$command"; then
    echo "$name could not be brought up to date" >&2
    return 1
  fi
}
