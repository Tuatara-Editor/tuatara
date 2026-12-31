Tuatara, an editor in Common Lisp after the ideas of Emacs, for the terminal and the desktop. @STATUS@

## What changed

(Written before the release is published.)

## Getting it

For x86-64 (x86_64) and ARM (aarch64) Linux; `uname -m` says which you have. Download what you need and `SHA256SUMS`, and check that nothing was broken on the way:

```sh
sha256sum -c --ignore-missing SHA256SUMS
```

To check that GitHub built a file from this repository at this version, download `tuatara-@VERSION@.attestation.json` too and use [GitHub's program](https://cli.github.com) `gh`, 2.68 or later; it needs no account:

```sh
gh attestation verify FILE --repo Tuatara-Editor/tuatara \
  --bundle tuatara-@VERSION@.attestation.json \
  --signer-workflow Tuatara-Editor/tuatara/.github/workflows/release.yml \
  --source-ref refs/tags/@VERSION@
```

**AppImage** is one file, nothing installed. `Tuatara-x86_64.AppImage` and `Tuatara-aarch64.AppImage` are for systems with glibc 2.43 or later (Ubuntu 26.04, Fedora 44 and newer); its window follows the desktop's light or dark style. `ldd --version` says which glibc you have. It needs GTK 4.20 or later too. Run it like this:

```sh
chmod +x Tuatara-x86_64.AppImage        # or Tuatara-aarch64.AppImage
./Tuatara-x86_64.AppImage FILE          # in this terminal
./Tuatara-x86_64.AppImage --gui FILE    # in a window of its own
./Tuatara-x86_64.AppImage --install-desktop
```

**Packages**, installed with the system's own package manager, which brings the libraries Tuatara needs:

```sh
sudo dnf install ./tuatara-@VERSION@-*.x86_64.rpm         # Fedora 44 and newer (aarch64.rpm on ARM)
sudo zypper install --allow-unsigned-rpm ./tuatara-@VERSION@-*.x86_64.rpm   # openSUSE Tumbleweed, Leap 16.1
sudo apt install ./tuatara_@VERSION@*_amd64.deb           # Ubuntu 26.04 and newer (_arm64.deb on ARM)
sudo pacman -U tuatara-@VERSION@*-x86_64.pkg.tar.zst      # Arch, x86_64 only
```

Then `tuatara FILE` starts it in the terminal and `tuatara --gui FILE` in a window; it is in the desktop's applications too.

Some features use programs of the system, and say so when one is missing (bubblewrap, ImageMagick, poppler, LibreOffice, a LaTeX, gpg, git, enchant). The README lists them.

## Trying it

`M-x tuatara-tutor` teaches the modal keys by editing a text with them. The modal keys are on by default: Escape for normal, `i` for insert; `(setf *modal-editing* nil)` in `~/.config/tuatara/init.lisp` gives plain Emacs-style keys. `M-x self-check` says what Tuatara finds on your system.

## Telling us

Open an issue with the **bug** label: what you did, what you expected and what happened, and the line `M-x tuatara-version` gives. For a security problem, use the private report in the Security tab instead.

## Sources and licences

Tuatara is GPL-3.0-or-later. `tuatara-sources.tar.zst` holds the sources this release is built from: Tuatara, the Lisp libraries compiled into it, Ghostty's terminal library with two of Ghostty's later fixes, and tree-sitter with every grammar at its pinned commit. The licences of SBCL, of those libraries and of every grammar go with every file of the release (`licenses/` and `grammars/licenses/`), and are in `/usr/share/licenses/tuatara/` once a package is installed. The AppImage bundles libraries of Ubuntu 26.04 (GTK 4, GLib, Cairo, Pango and what they need, many under the LGPL): `Tuatara-x86_64.AppImage.libraries.txt` (and the aarch64 one) lists each with its exact version, and `Tuatara-x86_64.AppImage.library-sources.tar.zst` (and the aarch64 one) holds the source of each at that version. Their licences are inside the AppImage, in `licenses/libraries/`. The AppImage begins with the AppImage runtime, which has libfuse (LGPL), squashfuse, zstd, zlib, musl and mimalloc linked in: their licences are in `licenses/appimage-runtime/`, and their sources in `appimage-runtime/` of the same `library-sources` file.

Built on GitHub from the tag `@VERSION@` (commit `@COMMIT@`).
