#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
#
# check-isa-baseline.sh — ISA baseline gate (M40.47; M40.87 adds rule 2).
#
# Fail-closed check that the built objects and sources keep the x86-64
# instruction-set baseline.  Two rules:
#
# 1. No AVX/VEX-encoded code in any object: everything is plain SSE4.2 code
#    so the binaries run on any x86-64 CPU since 2008 (Westmere).  The
#    regression this first guarded against was global -mavx -mavx2 cc-options
#    making GCC emit a VEX vpxor as the first instruction of
#    Hacl_HMAC_compute_sha2_512, which killed every HMAC-SHA-512 FFI call with
#    SIGILL on an AVX-less host.  Until M36E.3 (D06-C C2, 2026-12-15) three
#    AVX2 translation units of the EverCrypt ChaCha20-Poly1305 dispatch were
#    allowlisted behind its cpuid/XCR0 gate; the dispatch, its SIMD/AVX2 units
#    and its cpuid probe are removed and must stay removed.
#
# 2. (Decision T09) AES-256-GCM is the portable C that KaRaMeL extracts from
#    the verified Low* code: one code path, no cpuid dispatch, no AES-NI, no
#    PCLMULQDQ.  The EverCrypt/Vale AES-GCM sources must stay removed; the
#    extracted objects must be built; no C object may contain a cryptographic
#    extension instruction and no object may execute cpuid (the probe of the
#    removed ChaCha20-Poly1305 dispatch was the last); the FFI entry points must resolve to the
#    extracted code and nothing else; and the extracted loops must be loops,
#    not recursive calls (KaRaMeL -ftail-calls), so their stack use does not
#    depend on the C compiler's optimization level.  These rules hold on the
#    objects the build made from the sources in the tree and on the linked
#    executables: no executable may hold a symbol of the removed
#    implementation.  A C object in the build directory whose source is no
#    longer in the tree is a leftover of a removed source; it is listed and
#    not scanned (GHC links only the objects of the c-sources listed in
#    UmbraVox.cabal, which is what the executable check sees).  The same holds
#    for an object whose source is still in the tree but no longer listed in
#    UmbraVox.cabal (T13 left csrc/generated/mlkem768.c in place, compiled
#    nowhere: its old object still defines mlkem768_link_probe).
#
# Run inside the dev VM (via `./uv check isa-baseline`); needs a prior build.
# The strict build (the one that is packaged, L22-16) is read too: its
# objects' instructions and its executables' symbols.  `./uv check` does so
# when dist-newstyle/mvp-profile is there; scripts/dist-package-linux.sh runs
# `--strict-build DIR`, only that part, on the build it packages.
set -u
cd "$(dirname "$0")/.." || exit 2

strict_only=""
strict_dir=dist-newstyle/mvp-profile
if [ $# -gt 0 ]; then
  [ $# -eq 2 ] && [ "$1" = --strict-build ] && [ -n "$2" ] || { echo "usage: $0 [--strict-build DIR]" >&2; exit 2; }
  strict_only=1; strict_dir=$2
fi

fail=0
say_fail() { echo "  FAIL: $*"; fail=1; }

# ---------------------------------------------------------------------------
# 1. Source-level rules (cheap, build-independent).
# ---------------------------------------------------------------------------
# The cabal file without its comments (a comment starts with "--").
cabal_code=$(sed -E 's/(^|[[:space:]])--.*$/\1/' UmbraVox.cabal)

echo "[isa-baseline] cabal cc-options must not enable AVX or crypto extensions"
if printf '%s\n' "$cabal_code" | grep -nE '^\s*(cc-options|gcc-options|ghc-options):.*(-mavx|-march=|-mtune=|-mavx512)' \
   || printf '%s\n' "$cabal_code" | grep -nE '^\s+(-mavx|-march=|-mtune=native|-mavx512)'; then
  say_fail "UmbraVox.cabal enables AVX/march globally; the baseline is SSE4.2 everywhere (M36E.3: no AVX unit remains)"
fi
if printf '%s\n' "$cabal_code" | grep -nE '(^|[[:space:]])-(maes|mpclmul|msha|mgfni|mvaes|mvpclmulqdq)([[:space:]]|$)'; then
  say_fail "UmbraVox.cabal enables AES-NI/PCLMULQDQ/SHA extensions; decision T09: AES-256-GCM is the portable extracted C"
fi

echo "[isa-baseline] no '#pragma GCC target' anywhere in csrc (M36E.3: no per-unit ISA remains)"
if grep -rn 'pragma GCC target' csrc/ --include='*.c' --include='*.h' --include='*.S'; then
  say_fail "'#pragma GCC target' in csrc; the baseline is SSE4.2 everywhere"
fi

echo "[isa-baseline] M36E.3: the EverCrypt dispatch, its SIMD/AVX2 units and its cpuid probe must stay removed"
for f in csrc/hacl/EverCrypt_AutoConfig2.c csrc/hacl/EverCrypt_AutoConfig2.h \
         csrc/hacl/EverCrypt_Chacha20Poly1305.c csrc/hacl/EverCrypt_Chacha20Poly1305.h \
         csrc/hacl/EverCrypt_Cipher.c csrc/hacl/EverCrypt_Cipher.h \
         csrc/hacl/Hacl_AEAD_Chacha20Poly1305_Simd128.c csrc/hacl/Hacl_AEAD_Chacha20Poly1305_Simd256.c \
         csrc/hacl/Hacl_Chacha20_Vec128.c csrc/hacl/Hacl_Chacha20_Vec256.c \
         csrc/hacl/Hacl_MAC_Poly1305_Simd128.c csrc/hacl/Hacl_MAC_Poly1305_Simd256.c \
         csrc/hacl/libintvector.h csrc/hacl/internal/libintvector.h \
         csrc/hacl/umbravox_avx2_begin.h csrc/hacl/umbravox_avx2_end.h \
         csrc/hacl/cpuid-x86_64-linux.S csrc/hacl/cpuid-x86_64-darwin.S; do
  [ -e "$f" ] && say_fail "$f is back; ChaCha20-Poly1305 is the portable Hacl_AEAD_Chacha20Poly1305 (D06-C C2)"
done
if ls csrc/hacl/EverCrypt_* csrc/hacl/internal/EverCrypt_* >/dev/null 2>&1; then
  ls csrc/hacl/EverCrypt_* csrc/hacl/internal/EverCrypt_* 2>/dev/null | sed 's/^/        /'
  say_fail "EverCrypt files are back in csrc/hacl (D06-C: portable Hacl_* only)"
fi
evc=$(grep -rnE '#include "(EverCrypt_|libintvector|umbravox_avx2)|EverCrypt_[A-Za-z0-9]+_[a-z]' csrc --include='*.c' --include='*.h' --include='*.S' \
      | grep -vE '^[^:]+:[0-9]+:[[:space:]]*(/?\*|//)')
[ -z "$evc" ] || { echo "$evc" | head -5 | sed 's/^/        /'; say_fail "a source in csrc still includes or calls EverCrypt / the SIMD units"; }

echo "[isa-baseline] T09: the EverCrypt/Vale AES-GCM path must stay removed"
for f in csrc/hacl/bridge_aesgcm.c csrc/hacl/EverCrypt_AEAD.c csrc/hacl/EverCrypt_AEAD.h \
         csrc/hacl/Vale.c csrc/hacl/aesgcm-x86_64-linux.S csrc/hacl/aesgcm-x86_64-darwin.S \
         csrc/hacl/internal/EverCrypt_AEAD.h csrc/hacl/krml; do
  [ -e "$f" ] && say_fail "$f is back; AES-256-GCM has one code path, the extracted C in csrc/extracted"
done
old=$(grep -rnE 'EverCrypt_AEAD_|Vale_AEAD|Vale_aes|Hacl_AEAD_AES|aesgcm-x86_64' csrc --include='*.c' --include='*.S')
[ -z "$old" ] || { echo "$old" | head -5 | sed 's/^/        /'; say_fail "a compiled source still references the removed AES-NI AES-GCM implementation"; }

echo "[isa-baseline] T09: the extracted AES-256-GCM uses no cpuid and no crypto-extension intrinsic"
# Comments are stripped with the compiler, so prose that names what is absent
# does not count.  The vendored krmllib (csrc/krml) is scanned as it is: its
# only intrinsics are MSVC-only SSE2 (_mm_* in fstar_uint128_msvc.h).
for f in csrc/extracted/*.c csrc/extracted/*.h csrc/extracted/internal/*.h csrc/krml/runtime/*.c; do
  [ -f "$f" ] || { say_fail "$f is missing"; continue; }
  # The compiler's exit status is checked first: a compiler that fails gives an
  # empty listing, and an empty listing must never read as "nothing forbidden"
  # (UVX-SEC-001.11, audit M15).
  if ! pp=$(gcc -x c -fpreprocessed -dD -E -P "$f" 2>&1); then
    say_fail "$f could not be preprocessed: $(echo "$pp" | head -2 | tr '\n' ' ')"
    continue
  fi
  if echo "$pp" | grep -nE 'cpuid|xgetbv|xsetbv|__builtin_ia32|_mm_(aes|clmul)|intrin\.h|pragma GCC target'; then
    say_fail "$f uses a cpuid probe, a crypto-extension intrinsic or a target pragma (see the lines above)"
  fi
done
if grep -rnE 'cpuid|xgetbv|xsetbv|__builtin_ia32|_mm_aes|_mm_clmul' csrc/krml; then
  say_fail "csrc/krml uses a cpuid probe or a crypto-extension intrinsic (see the lines above)"
fi

echo "[isa-baseline] T09: the AES-256-GCM FFI entry points are defined once, by the adapter"
defs=$(grep -rlE '^[a-z_]*[[:space:]]*\**[[:space:]]*umbravox_aes256gcm_(encrypt|decrypt)[[:space:]]*\(' csrc --include='*.c' --include='*.S' | tr '\n' ' ')
[ "$defs" = "csrc/extracted/aesgcm.c " ] \
  || say_fail "umbravox_aes256gcm_encrypt/decrypt are defined in: ${defs:-nothing}; expected only csrc/extracted/aesgcm.c"
grep -q 'Impl_AES256GCM_Api_aes256_gcm_encrypt' csrc/extracted/aesgcm.c \
  || say_fail "csrc/extracted/aesgcm.c no longer calls the extracted implementation"

# ---------------------------------------------------------------------------
# The strict build (L22-16).
# ---------------------------------------------------------------------------
ext_re='aes(enc|enclast|dec|declast|keygenassist|imc)|pclmulqdq|vpclmulqdq|sha1(msg1|msg2|nexte|rnds4)|sha256(msg1|msg2|rnds2)|sha512[a-z0-9]*'
check_strict() {
  local cabal_sources objs o rel src x syms bad dis hits re n=0
  [ -d "$strict_dir/build" ] || { say_fail "no strict build under $strict_dir"; return; }
  cabal_sources=$(printf '%s\n' "$cabal_code" | grep -oE '(^|[[:space:]])csrc/[^[:space:],]+\.(c|S|s|cpp|cc)' | sed -E 's/^[[:space:]]+//')
  objs=$(find "$strict_dir/build" -path '*/UmbraVox-*/build/*' -name '*.o' | sort)
  [ -n "$objs" ] || { say_fail "no objects under $strict_dir/build"; return; }
  echo "[isa-baseline] strict build: instructions of the objects under $strict_dir"
  for o in $objs; do
    re='^v[a-z0-9]+$'
    case "$o" in
      */build/csrc/*.o)
        # Leftovers of removed or delisted sources are not linked.
        rel=${o##*/build/}; rel=${rel%.o}
        for src in "$rel.c" "$rel.S" "$rel.s" "$rel.cpp" "$rel.cc" ""; do
          [ -n "$src" ] && [ -e "$src" ] && printf '%s\n' "$cabal_sources" | grep -qxF "$src" && break
        done
        [ -n "$src" ] || continue
        re="^(v[a-z0-9]+|$ext_re|cpuid|xgetbv|xsetbv)\$" ;;
    esac
    dis=$(objdump -d --no-show-raw-insn "$o" 2>&1) || { say_fail "$o could not be disassembled"; continue; }
    hits=$(echo "$dis" | awk -v re="$re" '$1 ~ /:$/ && $2 ~ re && $2 !~ /^(vmcall|vmlaunch|vmresume|vmmcall|vmxoff|vmxon|vmptrld|vmptrst|vmclear|vmread|vmwrite|verr|verw)$/ {print $2}' | sort | uniq -c)
    [ -z "$hits" ] || { echo "$hits" | head -5 | sed 's/^/        /'; say_fail "$o holds instructions outside the baseline"; }
  done
  echo "[isa-baseline] strict build: symbols of the shipped executables"
  for x in $(find "$strict_dir/build" -type f -perm -u+x \( -name umbravox -o -name umbravox-headless \) | sort); do
    n=$((n+1))
    syms=$(nm "$x" 2>/dev/null) || { say_fail "cannot read the symbol table of $x"; continue; }
    [ -n "$syms" ] || { say_fail "the symbol table of $x is empty (stripped binary?)"; continue; }
    bad=$(echo "$syms" | grep -E ' [A-Za-z] (EverCrypt_|Vale_AEAD|Vale_aes|Hacl_AEAD_AES|Hacl_(AEAD_Chacha20Poly1305_Simd|Chacha20_Vec|MAC_Poly1305_Simd)(128|256)_)' | head -3)
    [ -z "$bad" ] || { echo "$bad" | sed 's/^/        /'; say_fail "$x holds a removed implementation (T09, M36E.3)"; }
    for re in Impl_AES256GCM_Api_aes256_gcm_encrypt umbravox_aes256gcm_encrypt Impl_SHA256_Api_sha256 sha256_hash; do
      [ "$(echo "$syms" | grep -cE " [TtWw] $re\$")" -eq 1 ] || say_fail "$x does not define $re exactly once"
    done
    bad=$(echo "$syms" | grep -E ' [TtWwDdRr] (UmbraVox[A-Za-z0-9]*_UmbraVoxziCryptozi(Generatedzi(FFIzi)?)?VRF_|vrf_link_probe$|vrf$)' | head -3)
    [ -z "$bad" ] || { echo "$bad" | sed 's/^/        /'; say_fail "$x holds VRF code (T14)"; }
  done
  [ "$n" -eq 2 ] || say_fail "expected the executables umbravox and umbravox-headless under $strict_dir, found $n"
}
if [ -n "$strict_only" ]; then
  check_strict
  [ "$fail" -eq 0 ] && echo "[isa-baseline] strict build OK"
  exit "$fail"
fi
if [ -d "$strict_dir/build" ]; then
  check_strict
else
  echo "[isa-baseline] NOTE: no strict build under $strict_dir; packaging checks the build it packages"
fi

# ---------------------------------------------------------------------------
# 2. Object-level scan of the build tree (needs ./uv build first).
# ---------------------------------------------------------------------------
objs=$(find dist-newstyle/build -path '*/UmbraVox-*/build/*' -name '*.o' 2>/dev/null | sort)
if [ -z "$objs" ]; then
  echo "  FAIL: no build objects under dist-newstyle/build — run ./uv build first"
  exit 1
fi

# Leftovers: C or assembly objects whose source is no longer in the tree.
# M40.87 found the objects of the removed AES-NI AES-GCM implementation that
# way in a persistent build directory (dated 2026-12-04, four days older than
# the build that was checked).  They are in no binary (section 4 looks at the
# linked executables), so they are reported and left out of every scan;
# `./uv clean` removes them.
# Delisted: the source is in the tree but no longer among the sources of
# UmbraVox.cabal (comments stripped), so nothing links its object either.
cabal_sources=$(printf '%s\n' "$cabal_code" | grep -oE '(^|[[:space:]])csrc/[^[:space:],]+\.(c|S|s|cpp|cc)' | sed -E 's/^[[:space:]]+//' | sort -u)
leftovers=""; delisted=""
for o in $objs; do
  case "$o" in
    */build/csrc/*.o)
      rel=${o##*/build/}; src=${rel%.o}
      found=""
      for ext in c S s cpp cc; do [ -e "$src.$ext" ] && found="$src.$ext" && break; done
      if [ -z "$found" ]; then
        leftovers="${leftovers:+$leftovers
}$o"
      elif ! printf '%s\n' "$cabal_sources" | grep -qxF "$found"; then
        delisted="${delisted:+$delisted
}$o"
      fi
      ;;
  esac
done
if [ -n "$leftovers" ]; then
  echo "[isa-baseline] NOTE: $(echo "$leftovers" | grep -c .) C/asm objects in the build directory have no source in the tree:"
  echo "$leftovers" | sed 's#^#        leftover of a removed source (not linked; the uv clean command removes it): #'
  for o in $leftovers; do objs=$(echo "$objs" | grep -v -F -x "$o"); done
fi
if [ -n "$delisted" ]; then
  echo "[isa-baseline] NOTE: $(echo "$delisted" | grep -c .) C/asm objects in the build directory come from sources UmbraVox.cabal no longer lists:"
  echo "$delisted" | sed 's#^#        leftover of a delisted source (not linked; the uv clean command removes it): #'
  for o in $delisted; do objs=$(echo "$objs" | grep -v -F -x "$o"); done
fi

# Objects allowed to contain VEX-encoded instructions (the case below): the
# three AVX2 translation units (has_vec256).  The Vale AES-GCM assembly, the
# fourth entry until M40.87, is removed.

# A mnemonic that starts with 'v' and is not a VMX instruction: GCC/LLVM only
# emit these with AVX enabled.  (VMX mnemonics such as vmread/vmwrite are
# filtered because GHC info tables live in .text and objdump decodes their
# bytes as junk instructions — never code.)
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
  # A disassembler failure is a failure of this gate: an empty listing must
  # never read as "no forbidden instruction" (UVX-SEC-001.11, audit M15).
  dis=$(objdump -d --no-show-raw-insn "$o" 2>&1) \
    || { echo "  FAIL: $o could not be disassembled: $(echo "$dis" | head -2 | tr '\n' ' ')"; exit 1; }
  hits=$(echo "$dis" | awk '$1 ~ /:$/ && $2 ~ /^v[a-z0-9]+$/ {print $2}' | sort | uniq -c | sort -rn)
  hits=$(echo "$hits" | while read -r n m; do [ -n "$m" ] && ! is_vmx "$m" && echo "$n $m"; done)
  if [ -n "$hits" ]; then
    echo "  FAIL: $base contains AVX/VEX instructions (the baseline is SSE4.2 everywhere):"
    echo "$hits" | head -5 | sed 's/^/        /'
    exit 1
  fi
done || fail=1

# The portable ChaCha20-Poly1305 the bridge calls is built, once (M36E.3).
for p in csrc/hacl/Hacl_AEAD_Chacha20Poly1305.o csrc/hacl/bridge_chacha20poly1305.o; do
  n=$(echo "$objs" | grep -c "/build/$p\$")
  [ "$n" -eq 1 ] || say_fail "object $p (ChaCha20-Poly1305 path) is built $n times; expected exactly once"
done

# ---------------------------------------------------------------------------
# 3. T09, object level: the C and assembly objects only (cabal keeps the
#    source directory under build/csrc/).  GHC objects are not disassembled
#    here: their info tables decode as junk instructions.
# ---------------------------------------------------------------------------
cobjs=$(echo "$objs" | grep '/build/csrc/.*\.o$')
[ -n "$cobjs" ] || say_fail "no C objects under */build/csrc/ — the library's C sources were not built"

# AES-256-GCM, its adapter and the krmllib runtime it links: six objects,
# each built exactly once.
for p in csrc/extracted/Impl_AES256GCM_Api.o csrc/extracted/aesgcm.o \
         csrc/krml/runtime/prims.o csrc/krml/runtime/fstar_int32.o \
         csrc/krml/runtime/fstar_uint8.o csrc/krml/runtime/fstar_uint32.o; do
  n=$(echo "$cobjs" | grep -c "/build/$p\$")
  [ "$n" -eq 1 ] || say_fail "object $p (AES-256-GCM path) is built $n times; expected exactly once"
done
# SHA-256 (D06-B): the extracted code and its adapter, each built exactly once.
for p in csrc/extracted/Impl_SHA256_Api.o csrc/extracted/sha256.o; do
  n=$(echo "$cobjs" | grep -c "/build/$p\$")
  [ "$n" -eq 1 ] || say_fail "object $p (SHA-256 path) is built $n times; expected exactly once"
done
# (Nothing more is required of the build directory here: an object of the
# removed implementation without a source is a leftover, see above; what is
# linked is checked in section 4.)

# Cryptographic extension instructions and cpuid: in no object (M36E.3
# removed the last cpuid user, the probe of the ChaCha20-Poly1305 dispatch).
echo "[isa-baseline] T09: scanning $(echo "$cobjs" | wc -l) C/asm objects for AES-NI/PCLMULQDQ/SHA-extension/cpuid instructions"
echo "$cobjs" | while read -r o; do
  base=${o##*/}
  re="^($ext_re|cpuid|xgetbv|xsetbv)\$"
  dis=$(objdump -d --no-show-raw-insn "$o" 2>&1) \
    || { echo "  FAIL: $o could not be disassembled: $(echo "$dis" | head -2 | tr '\n' ' ')"; exit 1; }
  hits=$(echo "$dis" | awk -v re="$re" '$1 ~ /:$/ && $2 ~ re {print $2}' | sort | uniq -c | sort -rn)
  if [ -n "$hits" ]; then
    echo "  FAIL: $base contains instructions outside the portable baseline:"
    echo "$hits" | head -6 | sed 's/^/        /'
    exit 1
  fi
done || fail=1

gcm_o=$(echo "$objs" | grep '/build/csrc/extracted/Impl_AES256GCM_Api\.o$' | head -1)
adp_o=$(echo "$objs" | grep '/build/csrc/extracted/aesgcm\.o$' | head -1)

# The extracted entry points and the FFI adapter: each symbol defined by
# exactly one C object, and the adapter bound to the extracted code.
echo "[isa-baseline] T09: the FFI entry points resolve to the extracted implementation"
if [ -n "$gcm_o" ] && [ -n "$adp_o" ]; then
  symtab=$(for o in $cobjs; do
    nm "$o" 2>/dev/null | awk -v o="$o" '$2 ~ /^[TtWw]$/ && $3 ~ /^(umbravox_aes256gcm_|umbravox_aesgcm_|Impl_AES256GCM_)/ {print $3, o}'
  done)
  for s in Impl_AES256GCM_Api_aes256_gcm_encrypt Impl_AES256GCM_Api_aes256_gcm_decrypt; do
    echo "$symtab" | grep -q "^$s $gcm_o\$" || say_fail "$gcm_o does not define $s"
  done
  for s in umbravox_aes256gcm_encrypt umbravox_aes256gcm_decrypt umbravox_aesgcm_link_probe; do
    echo "$symtab" | grep -q "^$s $adp_o\$" || say_fail "$adp_o does not define $s"
    [ "$(echo "$symtab" | grep -c "^$s ")" -eq 1 ] || say_fail "$s is defined by more than one C object"
  done
  for s in Impl_AES256GCM_Api_aes256_gcm_encrypt Impl_AES256GCM_Api_aes256_gcm_decrypt; do
    nm "$adp_o" | grep -q " U $s\$" || say_fail "$adp_o does not reference $s: the FFI is not bound to the extracted code"
  done
else
  say_fail "the extracted AES-256-GCM objects are not in the build tree (see above)"
fi

sha_o=$(echo "$objs" | grep '/build/csrc/extracted/Impl_SHA256_Api\.o$' | head -1)
sha_adp_o=$(echo "$objs" | grep '/build/csrc/extracted/sha256\.o$' | head -1)
echo "[isa-baseline] D06-B: the SHA-256 FFI entry points resolve to the extracted implementation"
if [ -n "$sha_o" ] && [ -n "$sha_adp_o" ]; then
  symtab=$(for o in $cobjs; do
    nm "$o" 2>/dev/null | awk -v o="$o" '$2 ~ /^[TtWw]$/ && $3 ~ /^(sha256_hash|sha256_link_probe|Impl_SHA256_Api_sha256)$/ {print $3, o}'
  done)
  echo "$symtab" | grep -q "^Impl_SHA256_Api_sha256 $sha_o\$" || say_fail "$sha_o does not define Impl_SHA256_Api_sha256"
  for s in sha256_hash sha256_link_probe; do
    echo "$symtab" | grep -q "^$s $sha_adp_o\$" || say_fail "$sha_adp_o does not define $s"
    [ "$(echo "$symtab" | grep -c "^$s ")" -eq 1 ] || say_fail "$s is defined by more than one C object"
  done
  nm "$sha_adp_o" | grep -q " U Impl_SHA256_Api_sha256\$" \
    || say_fail "$sha_adp_o does not reference Impl_SHA256_Api_sha256: the FFI is not bound to the extracted code"
else
  say_fail "the extracted SHA-256 objects are not in the build tree (see above)"
fi

# T13 / M36E.8: ML-KEM-768 is mlkem-native's portable C behind the adapter
# csrc/mlkem-native/integration/umbravox/mlkem768.o.  Its objects are in the
# T09 instruction scan above like every C object (no assembly exists under
# csrc/mlkem-native: ./uv check provenance); here the FFI binding.
mlk_adp_o=$(echo "$objs" | grep '/build/csrc/mlkem-native/integration/umbravox/mlkem768\.o$' | head -1)
mlk_kem_o=$(echo "$objs" | grep '/build/csrc/mlkem-native/mlkem/src/kem\.o$' | head -1)
echo "[isa-baseline] T13: the ML-KEM-768 FFI entry points resolve to mlkem-native through the adapter"
if [ -n "$mlk_adp_o" ] && [ -n "$mlk_kem_o" ]; then
  symtab=$(for o in $cobjs; do
    nm "$o" 2>/dev/null | awk -v o="$o" '$2 ~ /^[TtWw]$/ && $3 ~ /^(umbravox_mlkem768_(keypair|enc|dec)|mlkem768_link_probe|UMBRAVOX_MLKEM768_(keypair_derand|enc_derand|dec))$/ {print $3, o}'
  done)
  for s in umbravox_mlkem768_keypair umbravox_mlkem768_enc umbravox_mlkem768_dec mlkem768_link_probe; do
    echo "$symtab" | grep -q "^$s $mlk_adp_o\$" || say_fail "$mlk_adp_o does not define $s"
    [ "$(echo "$symtab" | grep -c "^$s ")" -eq 1 ] || say_fail "$s is defined by more than one C object"
  done
  for s in UMBRAVOX_MLKEM768_keypair_derand UMBRAVOX_MLKEM768_enc_derand UMBRAVOX_MLKEM768_dec; do
    echo "$symtab" | grep -q "^$s $mlk_kem_o\$" || say_fail "$mlk_kem_o does not define $s"
    nm "$mlk_adp_o" | grep -q " U $s\$" || say_fail "$mlk_adp_o does not reference $s: the FFI is not bound to mlkem-native"
  done
  nm "$mlk_kem_o" | grep -qE ' U (OQS_|PQCLEAN_|randombytes)' \
    && say_fail "$mlk_kem_o references liboqs, PQClean or randombytes: the runtime ML-KEM must use only HACL* SHA-3 and caller coins"
else
  say_fail "the mlkem-native objects are not in the build tree (see above)"
fi

# M36E.2 (D06-C): X25519 is HACL*'s portable Hacl_Curve25519_51 behind the
# own adapter csrc/hacl/bridge_x25519.c.  The ladder that was the runtime
# (csrc/fiat/bridge_x25519.c) is the test oracle csrc/oracle/ladder_x25519.c.
echo "[isa-baseline] M36E.2: the X25519 FFI entry points resolve to Hacl_Curve25519_51 through the adapter"
[ -e csrc/fiat/bridge_x25519.c ] && say_fail "csrc/fiat/bridge_x25519.c is back; the runtime X25519 is csrc/hacl/bridge_x25519.c (M36E.2)"
x_adp_o=$(echo "$cobjs" | grep '/build/csrc/hacl/bridge_x25519\.o$' | head -1)
x_hacl_o=$(echo "$cobjs" | grep '/build/csrc/hacl/Hacl_Curve25519_51\.o$' | head -1)
for p in csrc/hacl/bridge_x25519.o csrc/hacl/Hacl_Curve25519_51.o; do
  n=$(echo "$cobjs" | grep -c "/build/$p\$")
  [ "$n" -eq 1 ] || say_fail "object $p (X25519 path) is built $n times; expected exactly once"
done
if [ -n "$x_adp_o" ] && [ -n "$x_hacl_o" ]; then
  symtab=$(for o in $cobjs; do
    nm "$o" 2>/dev/null | awk -v o="$o" '$2 ~ /^[TtWw]$/ && $3 ~ /^(umbravox_x25519|umbravox_x25519_base|Hacl_Curve25519_51_(scalarmult|secret_to_public))$/ {print $3, o}'
  done)
  for s in umbravox_x25519 umbravox_x25519_base; do
    echo "$symtab" | grep -q "^$s $x_adp_o\$" || say_fail "$x_adp_o does not define $s"
    [ "$(echo "$symtab" | grep -c "^$s ")" -eq 1 ] || say_fail "$s is defined by more than one C object"
  done
  for s in Hacl_Curve25519_51_scalarmult Hacl_Curve25519_51_secret_to_public; do
    echo "$symtab" | grep -q "^$s $x_hacl_o\$" || say_fail "$x_hacl_o does not define $s"
    nm "$x_adp_o" | grep -q " U $s\$" || say_fail "$x_adp_o does not reference $s: the FFI is not bound to HACL* X25519"
  done
  nm "$x_adp_o" | grep -qE ' U (fiat_|ladder_oracle_|crypto_)' && say_fail "$x_adp_o references the csrc/fiat field code or an oracle: the runtime X25519 is HACL* only"
else
  say_fail "the HACL* X25519 objects are not in the build tree (see above)"
fi

# M36E.1 (D06-C): Ed25519 is HACL*'s portable Hacl_Ed25519 behind the own
# adapter csrc/hacl/bridge_ed25519.c, which adds the small-order refusal.
# Before it the binding computed in Haskell and csrc/fiat/bridge_ed25519.c, a
# C bridge nothing called, stood in for it; that file is removed.
echo "[isa-baseline] M36E.1: the Ed25519 FFI entry points resolve to Hacl_Ed25519 through the adapter"
[ -e csrc/fiat/bridge_ed25519.c ] && say_fail "csrc/fiat/bridge_ed25519.c is back; the runtime Ed25519 is csrc/hacl/bridge_ed25519.c (M36E.1)"
e_adp_o=$(echo "$cobjs" | grep '/build/csrc/hacl/bridge_ed25519\.o$' | head -1)
e_hacl_o=$(echo "$cobjs" | grep '/build/csrc/hacl/Hacl_Ed25519\.o$' | head -1)
for p in csrc/hacl/bridge_ed25519.o csrc/hacl/Hacl_Ed25519.o; do
  n=$(echo "$cobjs" | grep -c "/build/$p\$")
  [ "$n" -eq 1 ] || say_fail "object $p (Ed25519 path) is built $n times; expected exactly once"
done
if [ -n "$e_adp_o" ] && [ -n "$e_hacl_o" ]; then
  symtab=$(for o in $cobjs; do
    nm "$o" 2>/dev/null | awk -v o="$o" '$2 ~ /^[TtWw]$/ && $3 ~ /^(umbravox_ed25519_(public_key|sign|verify)|Hacl_Ed25519_(secret_to_public|sign|verify))$/ {print $3, o}'
  done)
  for s in umbravox_ed25519_public_key umbravox_ed25519_sign umbravox_ed25519_verify; do
    echo "$symtab" | grep -q "^$s $e_adp_o\$" || say_fail "$e_adp_o does not define $s"
    [ "$(echo "$symtab" | grep -c "^$s ")" -eq 1 ] || say_fail "$s is defined by more than one C object"
  done
  for s in Hacl_Ed25519_secret_to_public Hacl_Ed25519_sign Hacl_Ed25519_verify; do
    echo "$symtab" | grep -q "^$s $e_hacl_o\$" || say_fail "$e_hacl_o does not define $s"
    nm "$e_adp_o" | grep -q " U $s\$" || say_fail "$e_adp_o does not reference $s: the FFI is not bound to HACL* Ed25519"
  done
  nm "$e_adp_o" | grep -qE ' U (fiat_|umbravox_ed_|crypto_)' && say_fail "$e_adp_o references the csrc/fiat code or an oracle: the runtime Ed25519 is HACL* only"
else
  say_fail "the HACL* Ed25519 objects are not in the build tree (see above)"
fi

# ---------------------------------------------------------------------------
# 4. T09, the linked executables.
# ---------------------------------------------------------------------------
echo "[isa-baseline] T09: no linked executable holds the removed AES-NI AES-GCM; each that holds AES-256-GCM holds it once"
exes=$(find dist-newstyle/build -path '*/UmbraVox-*/*/*/build/*/*' -type f -perm -u+x 2>/dev/null | sort)
[ -n "$exes" ] || say_fail "no executables under dist-newstyle/build — run ./uv build first"
withgcm=0
for x in $exes; do
  syms=$(nm "$x" 2>/dev/null) || { say_fail "cannot read the symbol table of $x"; continue; }
  [ -n "$syms" ] || { say_fail "the symbol table of $x is empty (stripped binary?)"; continue; }
  bad=$(echo "$syms" | grep -E ' [A-Za-z] (EverCrypt_AEAD_|Vale_AEAD|Vale_aes|Hacl_AEAD_AES)' | head -3)
  [ -z "$bad" ] || { echo "$bad" | sed 's/^/        /'; say_fail "$x holds the removed AES-NI AES-GCM implementation"; }
  bad=$(echo "$syms" | grep -E ' [A-Za-z] (EverCrypt_|Hacl_(AEAD_Chacha20Poly1305_Simd|Chacha20_Vec|MAC_Poly1305_Simd)(128|256)_)' | head -3)
  [ -z "$bad" ] || { echo "$bad" | sed 's/^/        /'; say_fail "$x holds the removed EverCrypt dispatch or a SIMD/AVX2 unit (M36E.3)"; }
  if echo "$syms" | grep -qE ' [A-Za-z] (umbravox_aes256gcm_|Impl_AES256GCM_Api_aes256_gcm_)'; then
    withgcm=$((withgcm+1))
    for s in Impl_AES256GCM_Api_aes256_gcm_encrypt Impl_AES256GCM_Api_aes256_gcm_decrypt \
             umbravox_aes256gcm_encrypt umbravox_aes256gcm_decrypt umbravox_aesgcm_link_probe; do
      n=$(echo "$syms" | grep -cE " [TtWw] $s\$")
      [ "$n" -eq 1 ] || say_fail "$x defines $s $n times; expected exactly once"
    done
  fi
done
[ "$withgcm" -gt 0 ] || say_fail "no executable holds the extracted AES-256-GCM"
withsha=0
for x in $exes; do
  syms=$(nm "$x" 2>/dev/null) || continue
  if echo "$syms" | grep -qE ' [TtWw] (sha256_hash|Impl_SHA256_Api_sha256)$'; then
    withsha=$((withsha+1))
    for s in Impl_SHA256_Api_sha256 sha256_hash sha256_link_probe; do
      n=$(echo "$syms" | grep -cE " [TtWw] $s\$")
      [ "$n" -eq 1 ] || say_fail "$x defines $s $n times; expected exactly once"
    done
  fi
done
[ "$withsha" -gt 0 ] || say_fail "no executable holds the extracted SHA-256"

# The loops of the extracted code must be loops.  A recursive function is a
# self-call: `call <fn+..>` followed by a relocation to fn itself, or a
# `call`/`jmp` to fn with no relocation (a direct intra-section target).  An
# unrelocated `jmp <fn+..>` alone is a goto inside the function, which is
# what a loop is.  In an unlinked object a call to an external function also
# displays as `call <fn+..>`, so the relocation line that follows decides.
selfcalls_of() {
  objdump -dr --no-show-raw-insn "$1" | awk '
    /^[0-9a-f]+ <.*>:$/{ if (pc) n[fn]++; pc=0; pj=0; fn=$2; gsub(/[<>:]/,"",fn); next }
    /^[[:space:]]*[0-9a-f]+:[[:space:]]+R_X86_64/{
      if (pc || pj) { t=$3; sub(/-0x4$/,"",t); if (t==fn) n[fn]++ }
      pc=0; pj=0; next }
    /^[[:space:]]*[0-9a-f]+:/{
      if (pc) n[fn]++
      pc=0; pj=0
      t=$NF; gsub(/[<>]/,"",t); sub(/\+0x[0-9a-f]+$/,"",t)
      if (t==fn) { if ($2 ~ /^call/) pc=1; else if ($2 ~ /^jmp/) pj=1 }
      next }
    END{ if (pc) n[fn]++; for (f in n) print n[f], f }'
}
if [ -n "$sha_o" ]; then
  selfcalls=$(selfcalls_of "$sha_o")
  if [ -n "$selfcalls" ]; then
    echo "$selfcalls" | sed 's/^/        /'
    say_fail "the extracted SHA-256 calls itself (recursive functions: stack use depends on the C optimizer); extract with KaRaMeL -ftail-calls"
  fi
fi
if [ -n "$gcm_o" ]; then
  selfcalls=$(selfcalls_of "$gcm_o")
  if [ -n "$selfcalls" ]; then
    echo "$selfcalls" | sed 's/^/        /'
    say_fail "the extracted AES-256-GCM calls itself (recursive functions: stack use depends on the C optimizer); extract with KaRaMeL -ftail-calls"
  fi
  # The detector must not be vacuous: a recursive control function is reported.
  t=build/test-tmp/isa-baseline
  rm -rf "$t"; mkdir -p "$t" || { say_fail "cannot create $t"; t=""; }
  if [ -n "$t" ]; then
    printf 'static unsigned sum(unsigned n){ return n==0u ? 0u : n + sum(n-1u); }\nunsigned f(unsigned n){ return sum(n); }\n' > "$t/rec.c"
    if gcc -O0 -c "$t/rec.c" -o "$t/rec.o" 2>/dev/null; then
      ctl=$(selfcalls_of "$t/rec.o")
      case "$ctl" in
        *" sum") ;;
        *) say_fail "self-call control failed: a recursive control function was not reported ($ctl)";;
      esac
    else
      say_fail "cannot compile the self-call control"
    fi
    rm -rf "$t"
  fi
fi

# ---------------------------------------------------------------------------
# 5. Test-only oracles (csrc/PROVENANCE.tsv role test-oracle, 2026-12-15).
#    ./uv check provenance keeps their sources out of the library; this keeps
#    their code out of every linked executable but the test suite.
# ---------------------------------------------------------------------------
echo "[isa-baseline] test-oracle C (Monocypher; the X25519 ladder and its csrc/fiat field code; PQClean ML-KEM-768, SHA-2 and FIPS 202) only in umbravox-test"
# Monocypher: X25519, Ed25519 and, for oracle-symmetric (M36E.4), SHA-512,
# HMAC/HKDF-SHA-512, ChaCha20, Poly1305 and the AEAD.  PQClean common: the
# incremental SHA-2 and FIPS 202 entry points (unique to it; HACL* and
# mlkem-native prefix theirs).
oracle_re=' [TtWw] (ladder_oracle_x25519|fiat_25519_|crypto_x25519|crypto_ed25519_|crypto_sha512|crypto_chacha20_|crypto_poly1305|crypto_aead_|PQCLEAN_MLKEM768_CLEAN_|PQCLEAN_randombytes|sha(224|256|384|512)_inc_|(shake(128|256)|sha3_(256|384|512))_inc_)'
intest=0
testexe=0
for x in $exes; do
  syms=$(nm "$x" 2>/dev/null) || { say_fail "cannot read the symbol table of $x"; continue; }
  if [ "$(basename "$x")" = umbravox-test ]; then
    testexe=$((testexe+1))
    echo "$syms" | grep -qE "$oracle_re" && intest=$((intest+1))
  elif echo "$syms" | grep -qE "$oracle_re"; then
    echo "$syms" | grep -E "$oracle_re" | head -3 | sed 's/^/        /'
    say_fail "$x holds test-oracle code (Monocypher, the X25519 ladder or its csrc/fiat field code, or PQClean ML-KEM); oracles belong in umbravox-test only"
  fi
done
if [ "$testexe" -gt 0 ] && [ "$intest" -ne "$testexe" ]; then
  say_fail "umbravox-test does not hold the test oracles (Monocypher, the X25519 ladder, PQClean ML-KEM-768) its suites need"
fi

# ---------------------------------------------------------------------------
# 6. Decision T14 (M36E.9, 2026-12-15): the VRF follows the MVP.  The shipped
#    executables hold no VRF code; ./uv check mvp-reachability checks the
#    imports, this the linked result.  umbravox-test, whose suites exercise
#    the VRF, is the positive control: a pattern that no longer matches the
#    code there (a rename, a changed z-encoding) fails instead of passing.
# ---------------------------------------------------------------------------
echo "[isa-baseline] T14: no VRF code in the shipped executables (umbravox, umbravox-headless)"
vrf_re=' [TtWwDdRr] (UmbraVox[A-Za-z0-9]*_UmbraVoxziCryptozi(Generatedzi(FFIzi)?)?VRF_|vrf_link_probe$|vrf$)'
shipped_tui=0
shipped_headless=0
vrfintest=0
for x in $exes; do
  case "$(basename "$x")" in
    umbravox|umbravox-headless)
      [ "$(basename "$x")" = umbravox ] && shipped_tui=1 || shipped_headless=1
      syms=$(nm "$x" 2>/dev/null) || { say_fail "cannot read the symbol table of $x"; continue; }
      if echo "$syms" | grep -qE "$vrf_re"; then
        echo "$syms" | grep -E "$vrf_re" | head -3 | sed 's/^/        /'
        say_fail "$x holds VRF code; decision T14: the VRF follows the MVP"
      fi ;;
    umbravox-test)
      nm "$x" 2>/dev/null | grep -qE "$vrf_re" && vrfintest=1 ;;
  esac
done
[ "$shipped_tui" -eq 1 ] && [ "$shipped_headless" -eq 1 ] \
  || say_fail "a shipped executable is missing (umbravox, umbravox-headless): nothing checked is not a pass"
if [ "$testexe" -gt 0 ] && [ "$vrfintest" -ne 1 ]; then
  say_fail "the VRF symbol pattern matches nothing in umbravox-test: the T14 check is stale"
fi

if [ "$fail" -ne 0 ]; then
  echo "[isa-baseline] FAILED"
  exit 1
fi
echo "[isa-baseline] OK ($(echo "$objs" | wc -l) objects, $(echo "$exes" | wc -l) executables): no AVX, no cpuid and no EverCrypt anywhere; ChaCha20-Poly1305, X25519 and Ed25519 the portable HACL* code; AES-256-GCM and SHA-256 are the extracted portable C (no AES-NI, no SHA extensions, no cpuid, no recursion), AES-256-GCM in no executable next to the removed one; ML-KEM-768 bound to mlkem-native; test oracles only in umbravox-test; no VRF code in umbravox or umbravox-headless (T14); baseline elsewhere"
exit 0
