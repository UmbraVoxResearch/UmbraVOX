#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
#
# cavp-gcm-subset.sh -- derive the AES-256-GCM KAT files under test/vectors/cavp
# from NIST's CAVP GCM test vector archive.
#
#   unzip gcmtestvectors.zip -d <dir> && ./scripts/cavp-gcm-subset.sh <dir>
#
# The archive is https://csrc.nist.gov/CSRC/media/Projects/Cryptographic-Algorithm-Validation-Program/documents/mac/gcmtestvectors.zip
# (CAVS 14.0, generated 2012-08-31; sha256 of the zip and of the derived files are
# in test/vectors/cavp/README.md and test/vectors/SHA256SUMS).
#
# UmbraVOX's AES-256-GCM has 96-bit nonces and 128-bit tags only, so the files
# keep exactly the sections [IVlen = 96] ... [Taglen = 128] of the two 256-bit-key
# files, every line unchanged (CRLF included); everything else is dropped.
set -u
src=${1:?usage: $0 <directory holding gcmEncryptExtIV256.rsp and gcmDecrypt256.rsp>}
out=$(cd "$(dirname "$0")/.." && pwd)/test/vectors/cavp
subset() {
    awk '
        /^\[/ {
            split($0, a, / = /); k = substr(a[1], 2)
            hdr = hdr $0 "\n"
            if (k == "IVlen") iv96 = (a[2] + 0 == 96)
            if (k == "Taglen") {
                keep = (iv96 && a[2] + 0 == 128)
                if (keep) printf "%s", hdr
                hdr = ""
            }
            next
        }
        /^#/ { next }
        keep { print }
    ' "$1"
}
mkdir -p "$out" || exit 1
subset "$src/gcmEncryptExtIV256.rsp" > "$out/gcmEncryptExtIV256-iv96-tag128.rsp" || exit 1
subset "$src/gcmDecrypt256.rsp" > "$out/gcmDecrypt256-iv96-tag128.rsp" || exit 1
sha256sum "$out"/*.rsp
