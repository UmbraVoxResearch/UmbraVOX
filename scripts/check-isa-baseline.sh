#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
#
# check-isa-baseline.sh — ISA baseline gate (M40.47).
#
# Fail-closed check that the built objects and sources keep the x86-64
# instruction-set baseline: AVX/VEX-encoded code may exist ONLY in the
# translation units that are reached through EverCrypt's runtime cpuid/XCR0
# gate (has_vec256 / has_avx).  Everything else must be plain SSE4.2 code so
# the binaries run on any x86-64 CPU since 2008 (Westmere) — the regression
# this guards against was global -mavx -mavx2 cc-options making GCC emit a
# VEX vpxor as the first instruction of Hacl_HMAC_compute_sha2_512, which
# killed every HMAC-SHA-512 FFI call with SIGILL on an AVX-less host.
#
# Run inside the dev VM (via `./uv check isa-baseline`); needs a prior build.
set -u
cd "$(dirname "$0")/.." || exit 2

fail=0
say_fail() { echo "  FAIL: $*"; fail=1; }

# ---------------------------------------------------------------------------
# 1. Source-level rules (cheap, build-independent).
# ---------------------------------------------------------------------------
echo "[isa-baseline] cabal cc-options must not enable AVX globally"
if grep -nE '^\s*(cc-options|gcc-options|ghc-options):.*(-mavx|-march=|-mtune=native|-mavx512)' UmbraVox.cabal \
   || grep -nE '^\s+(-mavx|-march=|-mavx512)' UmbraVox.cabal; then
  say_fail "UmbraVox.cabal enables AVX/march globally; use csrc/hacl/umbravox_avx2_begin.h per translation unit"
fi

echo "[isa-baseline] '#pragma GCC target' may only live in the per-TU header"
if grep -rn 'pragma GCC target' csrc/ --include='*.c' --include='*.h' --include='*.S' \
   | grep -v '^csrc/hacl/umbravox_avx2_begin.h:'; then
  say_fail "stray '#pragma GCC target' outside csrc/hacl/umbravox_avx2_begin.h"
fi

echo "[isa-baseline] AVX2 translation units must be opened/closed with the project headers"
for f in csrc/hacl/Hacl_Chacha20_Vec256.c \
         csrc/hacl/Hacl_AEAD_Chacha20Poly1305_Simd256.c \
         csrc/hacl/Hacl_MAC_Poly1305_Simd256.c; do
  grep -q '#include "umbravox_avx2_begin.h"' "$f" || say_fail "$f: missing umbravox_avx2_begin.h"
  grep -q '#include "umbravox_avx2_end.h"' "$f"   || say_fail "$f: missing umbravox_avx2_end.h"
done

echo "[isa-baseline] runtime gates: dispatch must consult AutoConfig2 and arm the probe"
grep -q 'EverCrypt_AutoConfig2_has_vec256' csrc/hacl/EverCrypt_Chacha20Poly1305.c \
  || say_fail "EverCrypt_Chacha20Poly1305.c no longer gates on has_vec256"
grep -q 'EverCrypt_AutoConfig2_has_avx' csrc/hacl/EverCrypt_AEAD.c \
  || say_fail "EverCrypt_AEAD.c no longer gates on has_avx"
grep -q 'EverCrypt_AutoConfig2_init' csrc/hacl/bridge_chacha20poly1305.c \
  || say_fail "bridge_chacha20poly1305.c does not call EverCrypt_AutoConfig2_init"
grep -q 'EverCrypt_AutoConfig2_init' csrc/hacl/bridge_aesgcm.c \
  || say_fail "bridge_aesgcm.c does not call EverCrypt_AutoConfig2_init"

# ---------------------------------------------------------------------------
# 2. Object-level scan of the build tree (needs ./uv build first).
# ---------------------------------------------------------------------------
objs=$(find dist-newstyle/build -path '*/UmbraVox-*/build/*' -name '*.o' 2>/dev/null | sort)
if [ -z "$objs" ]; then
  echo "  FAIL: no build objects under dist-newstyle/build — run ./uv build first"
  exit 1
fi

# Objects allowed to contain VEX-encoded instructions: the Vale AES-GCM
# assembly (AVX-encoded AES-NI, dispatched only when has_avx && has_aesni &&
# has_pclmulqdq) and the three AVX2 translation units (has_vec256).
allowed='aesgcm-x86_64-linux\.o Hacl_Chacha20_Vec256\.o Hacl_AEAD_Chacha20Poly1305_Simd256\.o Hacl_MAC_Poly1305_Simd256\.o'

# A mnemonic that starts with 'v' and is not a VMX instruction: GCC/LLVM only
# emit these with AVX enabled.  (VMX mnemonics such as vmread/vmwrite are
# filtered because GHC info tables live in .text and objdump decodes their
# bytes as junk instructions — never code.)
# VMX mnemonics (exact set) — the only v* mnemonics objdump may print that are
# not AVX.  GHC info tables sit in .text after the code and decode as junk.
is_vmx() {
  case "$1" in
    vmcall|vmlaunch|vmresume|vmmcall|vmxoff|vmxon|vmptrld|vmptrst|vmclear|vmread|vmwrite|verr|verw|invvpid|inv_ept|encls|enclv) return 0;;
    *) return 1;;
  esac
}

echo "[isa-baseline] scanning $(echo "$objs" | wc -l) objects for VEX-encoded instructions"
echo "$objs" | while read -r o; do
  [ -f "$o" ] || continue
  base=${o##*/}
  case "$base" in aesgcm-x86_64-linux.o|Hacl_Chacha20_Vec256.o|Hacl_AEAD_Chacha20Poly1305_Simd256.o|Hacl_MAC_Poly1305_Simd256.o) continue;; esac
  hits=$(objdump -d --no-show-raw-insn "$o" 2>/dev/null | awk '$1 ~ /:$/ && $2 ~ /^v[a-z0-9]+$/ {print $2}' | sort | uniq -c | sort -rn)
  hits=$(echo "$hits" | while read -r n m; do [ -n "$m" ] && ! is_vmx "$m" && echo "$n $m"; done)
  if [ -n "$hits" ]; then
    echo "  FAIL: $base contains AVX/VEX instructions outside the runtime-gated allowlist:"
    echo "$hits" | head -5 | sed 's/^/        /'
    exit 1
  fi
done || fail=1

# The allowlisted AVX2 objects must still exist and actually be AVX2 (a
# missing object would mean the dispatch has nothing to dispatch to).
for n in Hacl_Chacha20_Vec256.o Hacl_AEAD_Chacha20Poly1305_Simd256.o Hacl_MAC_Poly1305_Simd256.o aesgcm-x86_64-linux.o; do
  o=$(echo "$objs" | grep "/$n\$" | head -1)
  [ -n "$o" ] || { say_fail "expected AVX2 object $n not found in build tree"; continue; }
  c=$(objdump -d --no-show-raw-insn "$o" | awk '$2 ~ /^v[a-z0-9]+$/' | wc -l)
  [ "$c" -gt 0 ] || { say_fail "$n is allowlisted as AVX2 but contains no VEX instructions (stale/miscompiled?)"; }
done

if [ "$fail" -ne 0 ]; then
  echo "[isa-baseline] FAILED"
  exit 1
fi
echo "[isa-baseline] OK: AVX confined to runtime-gated translation units; baseline elsewhere"
exit 0
