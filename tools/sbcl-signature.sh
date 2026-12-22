#!/usr/bin/env bash
# tools/sbcl-signature.sh --- Check the SBCL source tools/ci-setup.sh pins against its release manager's signature.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# SBCL's release manager signs, in sbcl-VERSION-crhodes.asc beside each
# release, the SHA-256 of the unpacked source, sbcl-VERSION-source.tar. Run
# when the SBCL of tools/ci-setup.sh is moved: it downloads the source the
# script names (checked against its sbcl_sha256), the signature, and the key
# of the fingerprint pinned here from keyserver.ubuntu.com, and passes only
# when the signature is good, made by that key, and names the SHA-256 of the
# source unpacked. The key is kept in a keyring made for the run and removed
# after, with the agent gpg starts for it; nothing of the account's own gpg
# is read or changed.
#
# Sourced, it only defines sbcl_signature_check SOURCE SIGNATURE KEY
# FINGERPRINT VERSION, the check itself on files already there: SOURCE the
# .tar.bz2, SIGNATURE the .asc, KEY the exported key, FINGERPRINT the key's
# whole fingerprint that must have signed.
# Usage: tools/sbcl-signature.sh
sbcl_signer=D6839CA0A67F74D9DFB70922EBD595A9100D63CD

sbcl_signature_check() {
  local source="$1" signature="$2" key="$3" fingerprint="$4" version="$5" gnupg said tar status=0
  gnupg="$(mktemp -d)" || return 1
  chmod 700 "$gnupg"
  {
    GNUPGHOME="$gnupg" gpg --batch -q --import "$key" 2>/dev/null &&
    said="$(GNUPGHOME="$gnupg" gpg --batch --status-fd 1 -q --decrypt "$signature" 2>/dev/null)" &&
    tar="$(bunzip2 -c "$source" | sha256sum | cut -d' ' -f1)"
  } || status=1
  GNUPGHOME="$gnupg" gpgconf --kill all 2>/dev/null
  rm -rf "$gnupg"
  if [ "$status" -ne 0 ]; then
    echo "sbcl-signature: the key, the signature or the source could not be read" >&2
    return 1
  fi
  # VALIDSIG's last field is the fingerprint of the primary key
  if ! grep -qE "^\[GNUPG:\] VALIDSIG .* $fingerprint\$" <<<"$said"; then
    echo "sbcl-signature: the signature is not a good one by $fingerprint" >&2
    return 1
  fi
  if ! grep -qE "^$tar  sbcl-$version-source\.tar\$" <<<"$said"; then
    echo "sbcl-signature: the signed sums do not name sbcl-$version-source.tar as $tar" >&2
    return 1
  fi
  echo "sbcl-signature: sbcl-$version-source.tar ($tar) is signed by $fingerprint"
}

if [ "${BASH_SOURCE[0]}" = "$0" ]; then
  set -euo pipefail
  root="$(cd "$(dirname "$0")/.." && pwd)"
  . "$root/tools/fetch.sh"
  eval "$(grep -E '^sbcl_(version|url|sha256)=' "$root/tools/ci-setup.sh")"
  work="$(mktemp -d)"
  trap 'rm -rf "$work"' EXIT
  checked_download "$sbcl_url" "$work/source.tar.bz2" "$sbcl_sha256"
  https_get "${sbcl_url%/*}/sbcl-$sbcl_version-crhodes.asc" > "$work/signature.asc"
  https_get "https://keyserver.ubuntu.com/pks/lookup?op=get&search=0x$sbcl_signer" > "$work/key.asc"
  sbcl_signature_check "$work/source.tar.bz2" "$work/signature.asc" "$work/key.asc" "$sbcl_signer" "$sbcl_version"
fi
