#!/usr/bin/env bash
# tools/distro-packages.sh --- Make Tuatara into Fedora, openSUSE, Ubuntu and Arch packages.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# Make build/packages/: an rpm for Fedora and openSUSE, an Ubuntu package (.deb)
# and an Arch package (.pkg.tar.zst), each installed with the system's own package
# manager, which also fetches the libraries Tuatara needs (GTK 4, ncurses,
# OpenSSL's crypto, zstd, the C++ runtime) and offers the programs some of its
# features run, recommended (enchant for spelling, bubblewrap, ImageMagick,
# poppler's tools, git, man-db with groff, libnotify, bsdtar, 7-Zip) or
# suggested (GnuPG, xdg-utils, LibreOffice, TeX Live): the packages
# *outside-programs* names (lisp/files/outside-programs.lisp), which a test
# holds the lists here to. The rpm names the libraries by their files, which
# both systems' packages provide, and a program by either system's name of its
# package where the two differ. All three hold Tuatara as tools/release.sh lays
# it out, in /usr/lib/tuatara/, with the command tuatara in /usr/bin, the
# desktop entries (Tuatara, and Tuatara (client), which opens files in a window
# of the daemon), written by the program itself, and the icons; each is made by
# its system's own tools (rpmbuild, dpkg-deb, makepkg) in a container of the
# system's image pinned in tools/containers.sh, kept between runs, by the
# functions of tools/packaging.sh. They are for Fedora 44 and Ubuntu 26.04 and
# later, openSUSE (Tumbleweed, which --check takes, and Leap 16.1) and Arch as
# they are, each for this machine's processor (x86_64 or aarch64). Arch has no
# aarch64 system of its own (Arch Linux ARM is another project), and the rpm is
# not tried on openSUSE's yet, so on aarch64 Fedora and Ubuntu are taken when
# none is named.
#
# The version is Tuatara's (tuatara.asd) with the day and commit it is made
# from, as each system writes a snapshot's; the packager is TUATARA_PACKAGER
# ("Name <address>"), else the project's name with a no-reply address.
#
# --check installs each package made in a new container of its system, with
# nothing else installed first, checks that every library Tuatara loads came
# with it, and on Fedora and openSUSE every recommended program, and that
# both desktop entries are in place, the client's starting a client, and runs
# tuatara --version there and then Tuatara itself in a terminal on a Rust
# file, which must show the file's mode line and colour its code, and M-x
# self-check, which must say that a test picture was drawn by the system's
# own ImageMagick; the container is removed after.
#
# --released makes nothing: it fetches the packages of the newest release on
# GitHub into build/released/, each checked against that release's SHA256SUMS,
# and checks them as --check does, so that a system's new ImageMagick, say,
# that Tuatara cannot use is found between two releases.
# Usage: tools/distro-packages.sh [--check | --released] [fedora] [opensuse] [ubuntu] [arch]
# (all four when none is named, Fedora and Ubuntu on aarch64)
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$root"
. tools/packaging.sh
. tools/fetch.sh

check=""
released=""
systems=()
for argument in "$@"; do
  case "$argument" in
    --check) check=t ;;
    --released) released=t ;;
    fedora|opensuse|ubuntu|arch) systems+=("$argument") ;;
    *) echo "Usage: tools/distro-packages.sh [--check | --released] [fedora] [opensuse] [ubuntu] [arch]" >&2
       exit 2 ;;
  esac
done
packaging_machine tools/distro-packages.sh

# the libraries the program loads, by the names it asks for (OpenSSL 3 or 4)
libraries="libgtk-4.so.1 libcairo.so.2 libncursesw.so.6 libcrypto.so.[34] libzstd.so.1 libstdc++.so.6"

# what is checked in the container a package is installed in (and script, which gives Tuatara a terminal)
package_check='
    set -e
    known=$(ldconfig -p)
    set -f; for name in '"$libraries"'; do
      echo "$known" | grep -q "^\s*$name " || { echo "$name is not installed" >&2; exit 1; }
    done
    tuatara --version
    for entry in tuatara tuatara-client; do
      [ -f /usr/share/applications/$entry.desktop ] || { echo "$entry.desktop is not installed" >&2; exit 1; }
    done
    grep -q "^Exec=tuatara --gui --client --fallback %F$" /usr/share/applications/tuatara-client.desktop ||
      { echo "tuatara-client.desktop does not start a client" >&2; exit 1; }
    completion=/usr/share/bash-completion/completions/tuatara
    [ -f $completion ] || { echo "the bash completion is not installed" >&2; exit 1; }
    bash -n $completion
    mkdir -p "$HOME/probe" && cd "$HOME/probe"
    printf "fn main() {}\n" > probe.rs
    TERM=xterm-256color timeout 30 script -qfc "stty rows 24 cols 80; tuatara probe.rs" screen >/dev/null 2>&1 || true
    grep -aq "probe.rs.*Rust" screen || { echo "Tuatara showed no mode line for probe.rs" >&2; exit 1; }
    grep -aqP "\x1b\[[0-9;]*mfn\x1b" screen || { echo "Tuatara did not colour probe.rs" >&2; exit 1; }
    # the window so tall that the whole report is on it
    { sleep 5; printf "\033xself-check\r"; sleep 40; } |
      TERM=xterm-256color timeout 50 script -qfc "stty rows 900 cols 400; tuatara probe.rs" report \
        >/dev/null 2>&1 || true
    grep -aq "a test picture was drawn" report ||
      { echo "Tuatara drew no picture:" >&2; grep -ao "a test picture[^[:cntrl:]]*" report >&2; exit 1; }'

# the programs the rpm recommends, which dnf and zypper install with it
recommended_check='
    for program in bwrap magick pdftotext pdftoppm git man groff notify-send bsdtar; do
      command -v $program >/dev/null || { echo "$program did not come with Tuatara" >&2; exit 1; }
    done
    command -v 7zz >/dev/null || command -v 7z >/dev/null || { echo "7-Zip did not come with Tuatara" >&2; exit 1; }
    ldconfig -p | grep -q "^\s*libenchant-2.so.2 " || { echo "Enchant did not come with Tuatara" >&2; exit 1; }'

# each system's package installed and run; Arch's suggests the programs it runs and installs none.
# openSUSE's container image turns recommended packages off, as an installed system does not, and the
# package built here is not signed
check_packages() {
  local system
  for system in "${systems[@]}"; do
    case "$system" in
      fedora) check_package tuatara fedora "$fedora_image" \
                "dnf -y -q install /tmp/package/$rpm_file util-linux-script" \
                "$package_check$recommended_check" ;;
      opensuse) check_package tuatara opensuse "$opensuse_image" \
                "zypper -n -q install --recommends --allow-unsigned-rpm /tmp/package/$rpm_file util-linux" \
                "$package_check$recommended_check" ;;
      ubuntu) check_package tuatara ubuntu "$ubuntu_image" "apt-get update -qq &&
                DEBIAN_FRONTEND=noninteractive apt-get install -y -qq /tmp/package/$deb_file" "$package_check" ;;
      arch) check_package tuatara arch "$arch_image" "pacman -Syu --noconfirm -q bubblewrap imagemagick &&
                pacman -U --noconfirm /tmp/package/$arch_file" "$package_check" ;;
    esac
  done
}

# the newest release's packages fetched into $out, and their names set as a build sets them
fetch_released() {
  local tag url sums file hash
  # the newest release published: GitHub lists drafts too to an account that may push, and their files cannot be
  # fetched by address; nothing when GitHub does not answer, so that the sentence below is said
  tag="$({ github_api 'repos/Tuatara-Editor/tuatara/releases?per_page=10' |
           python3 -I -c '
import json, sys
try:
    print(next(r["tag_name"] for r in json.load(sys.stdin) if not r.get("draft")))
except Exception:
    pass'; } || true)"
  [[ "$tag" =~ ^[0-9.]+$ ]] || { echo "GitHub names no release of Tuatara" >&2; exit 1; }
  url="https://github.com/Tuatara-Editor/tuatara/releases/download/$tag"
  sums="$(https_get "$url/SHA256SUMS")"
  mkdir -p "$out"
  for system in "${systems[@]}"; do
    case "$system" in
      fedora|opensuse) file=".*\.$processor\.rpm" ;;
      ubuntu) file=".*_$deb_processor\.deb" ;;
      arch) file=".*-$processor\.pkg\.tar\.zst" ;;
    esac
    read -r hash file < <(sed -nE "s/^([0-9a-f]{64}) [ *]($file)$/\1 \2/p" <<<"$sums") ||
      { echo "Tuatara $tag has no package for $system" >&2; exit 1; }
    [[ "$file" =~ ^[A-Za-z0-9._+-]+$ ]] || { echo "Tuatara $tag names a package oddly" >&2; exit 1; }
    checked_download "$url/$file" "$out/$file" "$hash" || exit 1
    case "$system" in fedora|opensuse) rpm_file="$file" ;; ubuntu) deb_file="$file" ;; arch) arch_file="$file" ;; esac
  done
  echo "Tuatara $tag, as released"
}

if [ -n "$released" ]; then
  out="$root/build/released"
  fetch_released
  check_packages
  exit 0
fi

out="$root/build/packages"
stage="$out/root"
version=$(tuatara_version .)
commit=$(git rev-parse --short=7 HEAD)
day=$(git log -1 --format=%cd --date=format:%Y%m%d HEAD)
changelog_day=$(LC_ALL=C git log -1 --format=%cd --date=format:'%a %b %d %Y' HEAD)
# who made the packages: TUATARA_PACKAGER ("Name <address>") when set, else the project's name
# and a no-reply address, never the git identity of whoever builds
packager="${TUATARA_PACKAGER:-Tuatara Editor <tuatara-editor@users.noreply.github.com>}"
# each system's way of writing a snapshot's version, and the file named by it
rpm_release="0.${day}git$commit"
deb_version="$version~git$day.$commit"
arch_version="$version.r$day.g$commit"
rpm_file="tuatara-$version-$rpm_release.$processor.rpm"
# the file's name with . for the ~, which GitHub takes out of the names of a release's files
deb_file="tuatara_${deb_version//\~/.}_$deb_processor.deb"
arch_file="tuatara-$arch_version-1-$processor.pkg.tar.zst"
summary="Text editor for the terminal and the desktop"
description="Tuatara edits text in the terminal and in a window of its own: Org
files, code with tree-sitter colours and language servers, CSV files of many
gigabytes, mail folders and directories of files, with DONKEY's modal keys or
plain ones."

tools/release.sh >/dev/null
# Tuatara's licence, Ghostty's (the terminal library), those of what the
# terminal library just built compiles in and each grammar's, a grammar's
# expression taken term by term, a choice of licences kept in parentheses;
# with either list missing, the script stops here
library_licences="$(cut -f2 build/terminal/licenses/licenses.tsv)"
grammar_licences="$(grep -v '^#' syntax/grammars.tsv | cut -f4)"
licences="GPL-3.0-or-later AND MIT"
while IFS= read -r licence; do
  case " AND $licences AND " in *" AND $licence AND "*) ;; *) licences="$licences AND $licence" ;; esac
done < <(printf '%s\n' "$library_licences" "$grammar_licences" |
         sed 's/ AND /\n/g' | sed '/ OR /{/^(/!s/.*/(&)/}' | sort -u)
rm -rf "$stage"
mkdir -p "$stage/usr/lib" "$stage/usr/bin" "$stage/usr/share/applications" \
         "$stage/usr/share/licenses/tuatara" "$stage/usr/share/man/man1" "$stage/usr/share/man/man5" \
         "$stage/usr/share/bash-completion/completions"
cp -a build/release/tuatara "$stage/usr/lib/tuatara"
# the manual pages go where man looks, gzipped as each system's packages have them
rm -rf "$stage/usr/lib/tuatara/man"
gzip -9n -c build/release/tuatara/man/tuatara.1 > "$stage/usr/share/man/man1/tuatara.1.gz"
gzip -9n -c build/release/tuatara/man/tuatara-init.5 > "$stage/usr/share/man/man5/tuatara-init.5.gz"
# the completion of the options goes where bash-completion looks
rm -rf "$stage/usr/lib/tuatara/completion"
cp build/release/tuatara/completion/tuatara "$stage/usr/share/bash-completion/completions/tuatara"
ln -s ../lib/tuatara/tuatara "$stage/usr/bin/tuatara"
# the desktop entries, written by the program as it writes them for --install-desktop
inside env TUATARA_DESKTOP_ENTRIES="$stage/usr/share/applications" build/release/tuatara/tuatara tuatara >/dev/null
if command -v desktop-file-validate >/dev/null; then
  desktop-file-validate "$stage/usr/share/applications/tuatara.desktop" \
                        "$stage/usr/share/applications/tuatara-client.desktop"
fi
cp -r data/icons "$stage/usr/share/icons"
cp LICENSE "$stage/usr/share/licenses/tuatara/LICENSE"
cp build/release/tuatara/terminal/LICENSE-ghostty "$stage/usr/share/licenses/tuatara/LICENSE-ghostty"
cp -r build/release/tuatara/terminal/licenses "$stage/usr/share/licenses/tuatara/terminal"
cp syntax/grammars.tsv "$stage/usr/share/licenses/tuatara/grammars.tsv"
cp -r build/release/tuatara/grammars/licenses "$stage/usr/share/licenses/tuatara/grammars"
cp -r build/release/tuatara/licenses/lisp build/release/tuatara/licenses/sbcl "$stage/usr/share/licenses/tuatara/"
chmod -R u=rwX,go=rX "$stage"

fedora() {
  package_rpm tuatara <<EOF
Name: tuatara
Version: $version
Release: $rpm_release
Summary: $summary
License: $licences
Packager: $packager
ExclusiveArch: $processor
AutoProv: no
Requires: libgtk-4.so.1()(64bit) libcairo.so.2()(64bit) libncursesw.so.6()(64bit) libzstd.so.1()(64bit)
Requires: (libcrypto.so.3()(64bit) or libcrypto.so.4()(64bit)) libstdc++.so.6()(64bit)
Recommends: (enchant2 or libenchant-2-2) bubblewrap ImageMagick (poppler-utils or poppler-tools) git-core >= 2.41
Recommends: (man-db or man >= 2) (groff-base or groff) (libnotify or libnotify-tools) bsdtar 7zip
Suggests: (gnupg2 or gpg2) xdg-utils libreoffice-writer libreoffice-calc libreoffice-impress
Suggests: texlive-xetex texlive-luatex

%description
$description

%install
cp -a /tmp/package/root/. %{buildroot}/

%files
/usr/lib/tuatara
/usr/bin/tuatara
/usr/share/applications/tuatara.desktop
/usr/share/applications/tuatara-client.desktop
/usr/share/icons/hicolor/*/apps/tuatara.*
/usr/share/man/man1/tuatara.1*
/usr/share/man/man5/tuatara-init.5*
/usr/share/bash-completion/completions/tuatara
%license /usr/share/licenses/tuatara

%changelog
* $changelog_day $packager - $version-$rpm_release
- Made from commit $commit
EOF
}

ubuntu() {
  local licences_note
  licences_note='The licences of SBCL (sbcl/), of the Lisp libraries compiled into the program'
  licences_note+=' (lisp/NAME/), of the terminal library (LICENSE-ghostty) and of what it compiles in'
  licences_note+=' (terminal/NAME/, terminal/licenses.tsv) and of each grammar (grammars/NAME/, grammars.tsv)'
  licences_note+=' are in /usr/share/licenses/tuatara/.'
  package_deb tuatara "$licences_note" <<EOF
Package: tuatara
Version: $deb_version
Architecture: $deb_processor
Maintainer: $packager
Installed-Size: $(du -sk "$stage" | cut -f1)
Depends: libc6 (>= 2.43), libgtk-4-1, libncursesw6, libssl3t64 | libssl3, libzstd1, libstdc++6
Recommends: libenchant-2-2, bubblewrap, imagemagick, poppler-utils, git (>= 1:2.41), man-db, groff-base,
 libnotify-bin, libarchive-tools, 7zip
Suggests: gnupg, xdg-utils, libreoffice-writer, libreoffice-calc, libreoffice-impress, texlive-xetex, texlive-luatex
Section: editors
Priority: optional
Description: $summary
$(sed 's/^/ /' <<<"$description")
EOF
}

arch() {
  package_arch tuatara <<EOF
pkgname=tuatara
pkgver=$arch_version
pkgrel=1
pkgdesc="$summary"
arch=($processor)
license=('${licences// AND /' '}')
depends=(glibc gcc-libs gtk4 cairo ncurses openssl zstd)
optdepends=('enchant: spelling'
            'bubblewrap: pictures, programs and grammars run shut in'
            'imagemagick: pictures'
            'libjpeg-turbo: pictures'
            'libtiff: pictures'
            'libwebp: pictures'
            'libheif: pictures'
            'librsvg: pictures'
            'libraw: pictures'
            'openjpeg2: pictures'
            'libjxl: pictures'
            'poppler: PDF files'
            'git>=2.41: the git interface'
            'man-db: manual pages'
            'groff: manual pages'
            'libnotify: notifications told on the desktop'
            'libarchive: zip, 7z, rar, ISO 9660 and cpio archives'
            '7zip: encrypted 7z and rar, more zip methods'
            'gnupg: encrypted files'
            'xdg-utils: files opened in the desktop programs'
            'libreoffice-fresh: pages of Office documents'
            'texlive-xetex: PDFs of Org and LaTeX files'
            'texlive-luatex: PDFs of Org and LaTeX files')
EOF
}

packaging_run "$check"
