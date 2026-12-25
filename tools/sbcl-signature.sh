#!/usr/bin/env bash
# tools/sbcl-signature.sh --- Check the SBCL source tools/ci-setup.sh pins against its release manager's signature.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
# SBCL's release manager signs, in sbcl-VERSION-crhodes.asc beside each
# release, the SHA-256 of the unpacked source, sbcl-VERSION-source.tar. Run
# when the SBCL of tools/ci-setup.sh is moved: it downloads the source the
# script names (checked against its sbcl_sha256), the signature, and the key
# of the fingerprint pinned here from keyserver.ubuntu.com, and passes only
# when the signature is good, made by that key, and names the SHA-256 of the
# source unpacked. A key revoked or expired since is refused, and so is a
# signature past its time: a person decides then. The key is kept in a keyring made for the run and removed
# after, with the agent gpg starts for it; nothing of the account's own gpg
# is read or changed.
#
# Sourced, it only defines sbcl_signature_check SOURCE SIGNATURE KEY
# FINGERPRINT VERSION, the check itself on files already there: SOURCE the
# .tar.bz2, SIGNATURE the .asc, KEY the exported key, FINGERPRINT the key's
# whole fingerprint that must have signed.
# Usage: tools/sbcl-signature.sh

# The key of SBCL's release manager. The key server is not trusted to say whose
# key it is, so the fingerprint is held here; it is the one the SBCL images for
# Docker (github.com/cl-docker-images/sbcl) hold their sources to as well.
sbcl_signer=D6839CA0A67F74D9DFB70922EBD595A9100D63CD

sbcl_signature_check() {
  local source="$1" signature="$2" key="$3" fingerprint="$4" version="$5" gnupg said="" signed="" tar="" told status=0
  gnupg="$(mktemp -d)" || return 1
  chmod 700 "$gnupg"
  {
    GNUPGHOME="$gnupg" gpg --batch -q --import "$key" 2>/dev/null &&
    # what gpg says and what the message says are kept apart: a message can hold any line gpg writes. A signature
    # with no message in it makes gpg read one from its input, which is empty here
    GNUPGHOME="$gnupg" gpg --batch -q --status-file "$gnupg/said" --output "$gnupg/signed" --decrypt "$signature" \
      </dev/null 2>/dev/null &&
    signed="$(cat "$gnupg/signed")" && tar="$(bunzip2 -c "$source" | sha256sum | cut -d' ' -f1)"
  } || status=1
  [ ! -e "$gnupg/said" ] || said="$(cat "$gnupg/said")"
  GNUPGHOME="$gnupg" gpgconf --kill all 2>/dev/null
  rm -rf "$gnupg"
  # gpg ends well and says VALIDSIG for a key revoked or expired too; only these lines tell
  told="$(awk '$1 == "[GNUPG:]" && $2 ~ /^(REVKEYSIG|EXPKEYSIG|EXPSIG|BADSIG|ERRSIG)$/ { print $2; exit }' <<<"$said")"
  if [ -n "$told" ]; then
    echo "sbcl-signature: the signature or its key is revoked, expired, bad or unknown: gpg says $told" >&2
    return 1
  fi
  if [ "$status" -ne 0 ]; then
    echo "sbcl-signature: the key, the signature or the source could not be read" >&2
    return 1
  fi
  # VALIDSIG's last field is the fingerprint of the primary key
  if ! grep -q '^\[GNUPG:\] GOODSIG ' <<<"$said" || ! grep -qE "^\[GNUPG:\] VALIDSIG .* $fingerprint\$" <<<"$said"; then
    echo "sbcl-signature: the signature is not a good one by $fingerprint" >&2
    return 1
  fi
  if ! grep -qE "^$tar  sbcl-$version-source\.tar\$" <<<"$signed"; then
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
