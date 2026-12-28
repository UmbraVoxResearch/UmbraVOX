#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
#
# dist-package-linux.sh — package the strict Linux x86-64 distributable
# (MVP-BUILD-01, UVS-BUILD-01). Runs INSIDE the dev VM only, as part of
# ./uv build; never on the host.
#
# usage: dist-package-linux.sh RUN_TOKEN SOURCE_DATE_EPOCH VERSION BUILDDIR STAGE_DIR \
#          --commit C --tree T --dirty 0|1 --dirty-digest D --commit-time N \
#          --registry-revision R --registry-sha256 S
#
# The options are the build's identity (review R08): the source commit and
# tree the host measured (the guest has no .git), its dirty flag and, when
# dirty, the digest of the dirty tree, the commit's time (the build's
# SOURCE_DATE_EPOCH), and the target registry the host used. They go into
# the package's BUILD-INFO.json and nowhere else; the host reads that record
# back from the archive and refuses a package that names another build.
#
# Writes STAGE_DIR/linux-x86_64/<artifact> and stage.json. The package is
# then extracted into a fresh directory and the EXTRACTED bytes are smoke
# tested with an empty environment; stage.json records smoke=PASS only when
# every check passed. The host validates the stage again before dist/.
set -euo pipefail

usage() { echo "usage: $0 RUN_TOKEN SOURCE_DATE_EPOCH VERSION BUILDDIR STAGE_DIR --commit C --tree T --dirty 0|1 --dirty-digest D --commit-time N --registry-revision R --registry-sha256 S" >&2; exit 2; }
[ $# -ge 5 ] || usage
TOKEN=$1 EPOCH=$2 VERSION=$3 BUILDDIR=$4 STAGE=$5
shift 5
COMMIT= TREE= DIRTY= DIRTY_DIGEST= COMMIT_TIME= REG_REV= REG_SHA=
while [ $# -gt 0 ]; do
  [ $# -ge 2 ] || usage
  case $1 in
    --commit) COMMIT=$2 ;;
    --tree) TREE=$2 ;;
    --dirty) DIRTY=$2 ;;
    --dirty-digest) DIRTY_DIGEST=$2 ;;
    --commit-time) COMMIT_TIME=$2 ;;
    --registry-revision) REG_REV=$2 ;;
    --registry-sha256) REG_SHA=$2 ;;
    *) usage ;;
  esac
  shift 2
done
case "$TOKEN" in *[!0-9a-f]*|'') echo "bad run token" >&2; exit 2;; esac
case "$EPOCH" in *[!0-9]*|'') echo "bad SOURCE_DATE_EPOCH" >&2; exit 2;; esac
case "$VERSION" in v[0-9]*.[0-9]*.[0-9]*) ;; *) echo "bad version $VERSION" >&2; exit 2;; esac
# hex WORD: a lower-case hex string of exactly $2 characters.
hex() { [ "${#1}" -eq "$2" ] && case "$1" in *[!0-9a-f]*|'') return 1;; *) return 0;; esac; }
hex "$COMMIT" 40 || { echo "bad --commit" >&2; exit 2; }
hex "$TREE" 40 || { echo "bad --tree" >&2; exit 2; }
case "$DIRTY" in 0|1) ;; *) echo "bad --dirty" >&2; exit 2;; esac
if [ "$DIRTY" = 1 ]; then
  hex "$DIRTY_DIGEST" 64 || { echo "bad --dirty-digest for a dirty tree" >&2; exit 2; }
else
  [ -z "$DIRTY_DIGEST" ] || { echo "--dirty-digest given for a clean tree" >&2; exit 2; }
fi
case "$COMMIT_TIME" in *[!0-9]*|'') echo "bad --commit-time" >&2; exit 2;; esac
[ "$COMMIT_TIME" = "$EPOCH" ] || { echo "--commit-time $COMMIT_TIME is not SOURCE_DATE_EPOCH $EPOCH" >&2; exit 2; }
case "$REG_REV" in ''|*[!A-Za-z0-9._-]*) echo "bad --registry-revision" >&2; exit 2;; esac
hex "$REG_SHA" 64 || { echo "bad --registry-sha256" >&2; exit 2; }

TARGET=linux-x86_64
NAME="umbravox-${VERSION}-${TARGET}-strict"
ARTIFACT="${NAME}.tar.gz"
CABAL=(cabal --builddir="$BUILDDIR" --constraint='UmbraVox +mvp-profile')
SRC=$(pwd)
WORK=$(mktemp -d /tmp/dist-pkg.XXXXXX)
trap 'rm -rf "$WORK"' EXIT
ROOT="$WORK/pkg/$NAME"
mkdir -p "$ROOT"/{bin,libexec,lib,share/doc/umbravox}

checks=()
pass() { checks+=("$1"); echo "dist: PASS $1"; }
fail() { echo "dist: FAIL $1" >&2; exit 1; }

# hardening FILE sets PIE (yes|no), RELRO (full|partial|none) and NX (yes|no)
# in the caller's shell from the headers readelf prints (owner decision
# REV-D4, review R11):
#  * PIE: readelf -h calls the type "DYN (Position-Independent Executable
#    ...)"; an ordinary executable is "EXEC (Executable file)" and a shared
#    object "DYN (Shared object file)", which is refused;
#  * RELRO: the GNU_RELRO program header (readelf -lW), full only when the
#    dynamic section binds everything now (readelf -dW: DT_BIND_NOW, or the
#    NOW flag in DT_FLAGS or DT_FLAGS_1; "BIND_NOW" in FLAGS is that flag),
#    partial without it (the PLT slots stay writable), none without the
#    segment;
#  * NX: the GNU_STACK header carries no execute flag.
# The function is never run in a command substitution on the requirement
# path: a fail inside one would not stop the script (review 2026-12-19).
hardening() {
  local f=$1 relro=no now=no flags
  PIE=no RELRO=none NX=no
  case $(readelf -h "$f" | sed -n 's/^  Type: *//p') in
    'DYN (Position-Independent Executable'*) PIE=yes ;;
    'EXEC (Executable file)') PIE=no ;;
    *) fail "$f: not an executable ELF (readelf -h)" ;;
  esac
  readelf -lW "$f" | grep -q '^  GNU_RELRO ' && relro=yes
  readelf -dW "$f" | grep -Eq '\(BIND_NOW\)|\((FLAGS|FLAGS_1)\) +.*\b(BIND_NOW|NOW)\b' && now=yes
  case $relro/$now in yes/yes) RELRO=full ;; yes/no) RELRO=partial ;; esac
  flags=$(readelf -lW "$f" | awk '$1 == "GNU_STACK" { print $(NF - 1) }')
  case $flags in ''|*E*) NX=no ;; *) NX=yes ;; esac
}

# require_hardened FILE is the requirement of REV-D4 on one executable:
# full RELRO and a non-executable stack. PIE is recorded, not required
# (documented exception, doc/RELEASES.md "Package hardening").
require_hardened() {
  hardening "$1"
  [ "$RELRO" = full ] || fail "$1: $RELRO RELRO: full RELRO (GNU_RELRO and BIND_NOW) is required (owner decision REV-D4)"
  [ "$NX" = yes ] || fail "$1: executable stack: a non-executable stack is required (owner decision REV-D4)"
}

# 1. The strict executables of this build.
for exe in umbravox umbravox-headless; do
  bin=$("${CABAL[@]}" list-bin "exe:$exe")
  [ -f "$bin" ] || fail "no built $exe at $bin"
  cp "$bin" "$ROOT/libexec/$exe"
done
built_line=$("$ROOT/libexec/umbravox" --version)
printf '%s\n' "$built_line" | grep -qx "umbravox $VERSION profile=strict build=[a-z-]*" \
  || fail "built umbravox is not the strict profile of $VERSION: $built_line"

# 2. Bundle the loader and every library both executables need.
for exe in umbravox umbravox-headless; do
  ldd "$ROOT/libexec/$exe" | tee "$WORK/ldd-$exe.txt" >/dev/null
  if grep -q 'not found' "$WORK/ldd-$exe.txt"; then fail "$exe: unresolved library"; fi
done
interp=$(patchelf --print-interpreter "$ROOT/libexec/umbravox")
[ "$(basename "$interp")" = ld-linux-x86-64.so.2 ] || fail "unexpected interpreter $interp"
cp -L "$interp" "$ROOT/lib/ld-linux-x86-64.so.2"
: > "$WORK/libs.txt"
awk '/=>/ {print $3}' "$WORK"/ldd-*.txt | sort -u | while read -r lib; do
  [ -f "$lib" ] || exit 1
  cp -L "$lib" "$ROOT/lib/"
  echo "$(basename "$lib") $(readlink -f "$lib")" >> "$WORK/libs.txt"
done
echo "ld-linux-x86-64.so.2 $(readlink -f "$interp")" >> "$WORK/libs.txt"
# (ldd lists the loader itself with "=>" on this glibc; the identical line
# is one library.) Two store paths for one library name cannot both be
# bundled: refused here, where the list is still raw.
[ -z "$(sort -u "$WORK/libs.txt" | cut -d' ' -f1 | sort | uniq -d)" ] \
  || fail "two bundled libraries have one name: $(sort -u "$WORK/libs.txt" | cut -d' ' -f1 | sort | uniq -d | tr '\n' ' ')"

# Nothing in the package may point back into the build machine's store.
for f in "$ROOT"/libexec/* "$ROOT"/lib/*; do
  chmod u+w "$f"
  case "$f" in */ld-linux-x86-64.so.2) continue;; esac
  patchelf --remove-rpath "$f"
done
# No hidden reference crypto (L22-16): read while the symbols are there.  The
# library archive of this build is the control that the search can find the
# Haskell references; then the ISA gate on this strict build.
reflib=$(find "$BUILDDIR" -type f -name 'libHSUmbraVox-*.a' ! -name '*_p.a')
[ -n "$reflib" ] && [ "$(printf '%s\n' "$reflib" | wc -l)" -eq 1 ] || fail "not exactly one library archive under $BUILDDIR: $reflib"
# The development test program, when this cache holds it, is a second control.
ctl=()
testbin=$(find "$SRC/dist-newstyle/build" -type f -name umbravox-test -perm -u+x 2>/dev/null | head -1)
[ -z "$testbin" ] || ctl=(--control-exe "$testbin")
SECONDS=0
bash "$SRC/scripts/check-reference-crypto.sh" --control-lib "$reflib" "${ctl[@]}" "$ROOT/libexec/umbravox" "$ROOT/libexec/umbravox-headless" \
  || fail "reference crypto in a packaged executable (L22-16)"
pass "no reference or test-oracle code in the packaged executables (${SECONDS}s)"
SECONDS=0
bash "$SRC/scripts/check-isa-baseline.sh" --strict-build "$BUILDDIR" || fail "ISA baseline of the strict build"
pass "ISA baseline of the strict build (${SECONDS}s)"
strip "$ROOT"/libexec/*
# The library list for the provenance and BUNDLED-LIBRARIES.txt: the digest
# of each library as packaged (after the steps above), its name and the
# store path it came from -- the shape tools/pkg/dist (ParseBundledLibraries)
# reads. There is no separate check that each listed name is in lib/: a
# library that was not copied leaves an empty digest on its line, and
# `provenance generate` refuses that list (ParseBundledLibraries wants 64
# hex characters), so the packaging fails closed either way.
sort -u "$WORK/libs.txt" | while read -r base origin; do
  printf '%s  %s  %s\n' "$(sha256sum "$ROOT/lib/$base" | cut -d' ' -f1)" "$base" "$origin"
done > "$WORK/libs.final"
mv "$WORK/libs.final" "$WORK/libs.txt"

# 2b. Hardening of the executables as packaged (owner decision REV-D4, review
#     R11): full RELRO (GNU_RELRO and BIND_NOW; UmbraVox.cabal links the two
#     executables with -z relro -z now) and a non-executable stack are
#     required of both; PIE is recorded, not required (documented exception:
#     the pinned GHC 9.14.1 ships its static libraries as position-dependent
#     code, doc/RELEASES.md "Package hardening"). The measurements are made
#     on the files that go into the archive, written into HARDENING.txt and
#     stage.json, measured again on the extracted package (section 6) and
#     read a third time by the host from the archive (tools/pkg/dist); all
#     three must agree.
#     Controls first, built here with gcc with known properties (the cc
#     wrapper of the dev VM links PIE by default, hence -no-pie): the judge
#     must read each as it was built, and the requirement must refuse the
#     ones that are not full RELRO or have an executable stack, so the
#     checks below cannot pass vacuously.
declare -A H_PIE H_RELRO H_NX
printf 'int main(void){return 0;}\n' > "$WORK/hl.c"
gcc -no-pie "$WORK/hl.c" -o "$WORK/hl-partial" || fail "control: gcc -no-pie"
gcc -no-pie -Wl,-z,norelro -Wl,-z,now "$WORK/hl.c" -o "$WORK/hl-norelro" || fail "control: gcc -z norelro"
gcc -no-pie -Wl,-z,relro,-z,now "$WORK/hl.c" -o "$WORK/hl-full" || fail "control: gcc -z now"
gcc -fPIE -pie -Wl,-z,relro,-z,now "$WORK/hl.c" -o "$WORK/hl-pie" || fail "control: gcc -pie -z now"
gcc -fPIE -pie -z execstack -Wl,-z,relro,-z,now "$WORK/hl.c" -o "$WORK/hl-execstack" || fail "control: gcc -z execstack"
hardening "$WORK/hl-partial"
[ "$PIE" = no ] && [ "$RELRO" = partial ] && [ "$NX" = yes ] || fail "control: -no-pie read as pie=$PIE relro=$RELRO nx=$NX"
hardening "$WORK/hl-norelro"
[ "$PIE" = no ] && [ "$RELRO" = none ] && [ "$NX" = yes ] || fail "control: -z norelro read as pie=$PIE relro=$RELRO nx=$NX"
hardening "$WORK/hl-full"
[ "$PIE" = no ] && [ "$RELRO" = full ] && [ "$NX" = yes ] || fail "control: -no-pie -z now read as pie=$PIE relro=$RELRO nx=$NX"
hardening "$WORK/hl-pie"
[ "$PIE" = yes ] && [ "$RELRO" = full ] && [ "$NX" = yes ] || fail "control: -pie -z now read as pie=$PIE relro=$RELRO nx=$NX"
hardening "$WORK/hl-execstack"
[ "$PIE" = yes ] && [ "$RELRO" = full ] && [ "$NX" = no ] || fail "control: -z execstack read as pie=$PIE relro=$RELRO nx=$NX"
for c in hl-partial:partial hl-norelro:none; do
  if msg=$(require_hardened "$WORK/${c%%:*}" 2>&1); then fail "control: ${c%%:*} passed the requirement"; fi
  case $msg in *"${c##*:} RELRO"*) ;; *) fail "control: the refusal of ${c%%:*} does not name its RELRO state: $msg";; esac
done
if msg=$(require_hardened "$WORK/hl-execstack" 2>&1); then fail "control: an executable stack passed the requirement"; fi
case $msg in *"executable stack"*) ;; *) fail "control: the refusal of the executable stack does not name it: $msg";; esac
pass "control: the hardening judge reads gcc-built executables as built (partial RELRO, no RELRO, full RELRO without and with PIE, an executable stack), and the requirement refuses partial RELRO, no RELRO and an executable stack"

for exe in umbravox umbravox-headless; do
  require_hardened "$ROOT/libexec/$exe"
  H_PIE[$exe]=$PIE H_RELRO[$exe]=$RELRO H_NX[$exe]=$NX
done
pass "hardening: both executables are full RELRO (GNU_RELRO and BIND_NOW) with a non-executable stack; PIE umbravox=${H_PIE[umbravox]} umbravox-headless=${H_PIE[umbravox-headless]} (recorded; PIE is the documented exception of REV-D4 when it reads no)"
meas=""
for exe in umbravox umbravox-headless; do
  meas="$meas$(printf '  %-26s %s' "libexec/$exe" "PIE: ${H_PIE[$exe]}    RELRO: ${H_RELRO[$exe]}    NX stack: ${H_NX[$exe]}")"$'\n'
done
awk -v m="$meas" '{ if ($0 == "@MEASUREMENTS@") printf "%s", m; else print }' "$SRC/packaging/linux-x86_64/HARDENING.txt" \
  | sed "s/@VERSION@/$VERSION/g; s/@TARGET@/$TARGET/g" > "$ROOT/share/doc/umbravox/HARDENING.txt"
grep -q '@[A-Z][A-Z]*@' "$ROOT/share/doc/umbravox/HARDENING.txt" && fail "HARDENING.txt: a placeholder was not replaced"

# 3. Entry points: run through the bundled loader with only bundled libraries.
#    packaging/linux-x86_64/launcher.sh is the reviewed template (owner
#    decision REV-D4: the package is found through the launcher's real path,
#    symbolic links followed; every LD_* variable is removed before exec).
for exe in umbravox umbravox-headless; do
  sed "s/@VERSION@/$VERSION/g; s/@TARGET@/$TARGET/g; s/@EXE@/$exe/g" \
    "$SRC/packaging/linux-x86_64/launcher.sh" > "$ROOT/bin/$exe"
  grep -q '@[A-Z][A-Z]*@' "$ROOT/bin/$exe" && fail "launcher $exe: a placeholder was not replaced"
  sh -n "$ROOT/bin/$exe" || fail "launcher $exe: shell syntax"
done

# 4. Documents.
cp "$SRC/LICENSE" "$SRC/NOTICE" "$SRC/doc/USER-GUIDE.md" "$ROOT/share/doc/umbravox/"
# The helper guide and its unit file; installing the package enables nothing.
cp "$SRC/doc/RUN-A-HELPER.md" "$ROOT/share/doc/umbravox/"
mkdir -p "$ROOT/share/umbravox"
cp "$SRC/packaging/linux-x86_64/umbravox-helper.service" "$ROOT/share/umbravox/"
sed "s/@VERSION@/$VERSION/g; s/@NAME@/$NAME/g" "$SRC/packaging/linux-x86_64/INSTALL.txt" \
  > "$ROOT/share/doc/umbravox/INSTALL.txt"
# HARDENING.txt was written in section 2b from the measurements made on the
# packaged executables (so it cannot describe another state).
cat > "$ROOT/share/doc/umbravox/STATUS.txt" <<EOF
UmbraVOX $VERSION, $TARGET, strict profile.

STATUS: UNSIGNED DEVELOPMENT BUILD. NOT A PRODUCTION RELEASE.

UmbraVOX has not been independently verified.
No outside experts have checked its security yet.

This package was produced by a normal ./uv build. It is not signed and not
authorised for publication. A production release requires every acceptance
gate and the project owner's authorisation of its exact SHA-256 digest. A
release may go out without the independent expert reviews, and then says so.

Source: commit $COMMIT (tree $TREE), $( [ "$DIRTY" = 1 ] && echo "dirty" || echo "clean" ) working tree.
Target registry: $REG_REV. Build record: BUILD-INFO.json in this directory.
EOF
# bundled_libraries writes share/doc/umbravox/BUNDLED-LIBRARIES.txt to stdout.
bundled_libraries() {
  echo "Libraries bundled with UmbraVOX $VERSION ($TARGET), with their build origin."
  echo "Their licenses and texts: THIRD-PARTY-NOTICES.txt and licenses/ in this"
  echo "directory; sbom.cdx.json is the machine-readable inventory. Corresponding"
  echo "source: the nixpkgs revision pinned in flake.lock."
  echo
  cat "$WORK/libs.txt"
}
bundled_libraries > "$ROOT/share/doc/umbravox/BUNDLED-LIBRARIES.txt"

# 4b. The package's provenance (review R08, R12): BUILD-INFO.json binds the
#     package to its build (status, version, target, profile, the source
#     identity, the target registry, the toolchain, the digests of the
#     files beside it); sbom.cdx.json is the CycloneDX 1.5 inventory of every
#     third-party component (bundled shared libraries from the list above,
#     the Haskell libraries of the cabal plan's closure, the C components of
#     csrc/PROVENANCE.tsv); THIRD-PARTY-NOTICES.txt and licenses/ carry the
#     license of each and its text (tools/pkg/dist/licenses.go, packaging/
#     licenses). tools/cmd/umbravox-vm is built here from this tree with the
#     dev VM's Go and writes them with the same code the host later reads
#     the archive with; a component without a license entry, a missing text
#     or an output the reader would refuse stops the packaging. The SBOM's
#     timestamp is SOURCE_DATE_EPOCH (the commit's time), so two builds of
#     one tree write the same bytes; no run token goes into the package.
#     GOFLAGS is empty as in the host's own build (./uv); the module has one
#     dependency, a local replace, so nothing is fetched (GOPROXY=off). The
#     build must leave go.mod and go.sum as they are: a build that needs to
#     rewrite them is not the build of this tree.
command -v go >/dev/null 2>&1 || fail "provenance: go is not in the dev VM (the package SBOM and notices are generated by tools/cmd/umbravox-vm)"
GOMOD_BEFORE=$(cat "$SRC/tools/go.mod" "$SRC/tools/go.sum" | sha256sum | cut -d' ' -f1)
( cd "$SRC/tools" && GOPROXY=off GOSUMDB=off GOWORK=off GOFLAGS= GOTOOLCHAIN=local \
    GOCACHE="$WORK/gocache" GOTMPDIR="$WORK" go build -o "$WORK/umbravox-vm" ./cmd/umbravox-vm ) \
  || fail "provenance: building tools/cmd/umbravox-vm in the dev VM failed"
GOMOD_AFTER=$(cat "$SRC/tools/go.mod" "$SRC/tools/go.sum" | sha256sum | cut -d' ' -f1)
[ "$GOMOD_BEFORE" = "$GOMOD_AFTER" ] || fail "provenance: the go build changed tools/go.mod or tools/go.sum"
TOOLCHAIN_GHC=$(ghc --numeric-version)
TOOLCHAIN_CABAL=$(cabal --numeric-version)
TOOLCHAIN_GCC=$(gcc -dumpfullversion)
TOOLCHAIN_GLIBC=$(basename "$(dirname "$(dirname "$(readlink -f "$interp")")")")
TOOLCHAIN_VM=$(readlink -f /run/current-system)
# provenance_args sets PROV_ARGS to the identity flags of both provenance
# subcommands ($1 is the commit to bind to). An array, so that an empty
# --dirty-digest stays one argument.
provenance_args() {
  PROV_ARGS=(--version "$VERSION" --target "$TARGET" --profile strict
    --commit "$1" --tree "$TREE" --dirty "$DIRTY" --dirty-digest "$DIRTY_DIGEST"
    --commit-time "$COMMIT_TIME" --registry-revision "$REG_REV" --registry-sha256 "$REG_SHA")
}
provenance_args "$COMMIT"
"$WORK/umbravox-vm" provenance generate --root "$SRC" --builddir "$BUILDDIR" --libs "$WORK/libs.txt" \
    --out "$WORK/prov" --epoch "$EPOCH" --ghc "$TOOLCHAIN_GHC" --cabal "$TOOLCHAIN_CABAL" --gcc "$TOOLCHAIN_GCC" \
    --glibc "$TOOLCHAIN_GLIBC" --vm-system "$TOOLCHAIN_VM" "${PROV_ARGS[@]}" \
  || fail "provenance: generating the package's SBOM, notices and license texts failed"
for m in BUILD-INFO.json sbom.cdx.json THIRD-PARTY-NOTICES.txt licenses; do
  [ -e "$WORK/prov/share/doc/umbravox/$m" ] || fail "provenance: $m was not written"
  cp -r "$WORK/prov/share/doc/umbravox/$m" "$ROOT/share/doc/umbravox/"
done
[ "$(find "$ROOT/share/doc/umbravox/licenses" -type f | wc -l)" -gt 0 ] || fail "provenance: no license text in the package"
pass "provenance: BUILD-INFO.json, sbom.cdx.json, THIRD-PARTY-NOTICES.txt and $(find "$ROOT/share/doc/umbravox/licenses" -type f | wc -l) license texts written for commit $COMMIT ($([ "$DIRTY" = 1 ] && echo dirty || echo clean) tree), registry $REG_REV"

# 5. Deterministic archive.
find "$WORK/pkg" -type d -exec chmod 0755 {} +
find "$WORK/pkg" -type f -exec chmod 0644 {} +
chmod 0755 "$ROOT"/bin/* "$ROOT"/libexec/* "$ROOT/lib/ld-linux-x86-64.so.2"
mkdir -p "$STAGE/$TARGET"
tar --sort=name --mtime="@$EPOCH" --owner=0 --group=0 --numeric-owner \
    --format=gnu -C "$WORK/pkg" -cf - "$NAME" | gzip -n -9 > "$STAGE/$TARGET/$ARTIFACT"

# 6. Smoke test the exact archive bytes, extracted afresh, empty environment,
#    under a path with spaces.
X="$WORK/ex tract"
mkdir -p "$X"
tar -C "$X" -xzf "$STAGE/$TARGET/$ARTIFACT"
P="$X/$NAME"
run() { env -i HOME=/nonexistent PATH=/run/current-system/sw/bin "$@"; }

line=$(run "$P/bin/umbravox" --version) || fail "extracted umbravox --version"
[ "$line" = "$built_line" ] || fail "extracted version line differs: $line (built: $built_line)"
case "$line" in *"profile=strict"*) pass "version: ${line%%$'\n'*}";; *) fail "not strict: $line";; esac

run "$P/bin/umbravox" --help > "$WORK/help.txt" || fail "umbravox --help"
grep -q "usage: umbravox" "$WORK/help.txt" && pass "help"

# unresolved LISTING ROOT judges the bundled loader's --list output of one
# executable: every "name => path (address)" line must name a library under
# ROOT/lib. A "=>" line of another shape is refused, never dropped -- above
# all "name => not found", a library the loader cannot find. (The parser that
# made this check safe for a path with spaces dropped such a line silently;
# review of 2026-12-19, blocking finding 1.)
unresolved() {
  local bad
  bad=$(grep '=>' "$1" | grep -v ' (0x[0-9a-f]*)$' || true)
  [ -z "$bad" ] || fail "a library the loader did not resolve to an address: $bad"
  bad=$(sed -n 's/^[^=]*=> \(.*\) (0x[0-9a-f]*)$/\1/p' "$1" | grep -v "^$2/lib/" || true)
  [ -z "$bad" ] || fail "resolves libraries outside the package: $bad"
}

# Control: on synthetic listings the judge refuses "=> not found" and a library
# outside the package (the vDSO and the loader line carry no "=>" and are not
# judged), and accepts one that resolves under ROOT/lib.
printf '\tlibmissing.so.1 => not found\n' > "$WORK/resolve-control.txt"
if msg=$(unresolved "$WORK/resolve-control.txt" "$P" 2>&1); then fail "control: '=> not found' was accepted"; fi
case $msg in *libmissing.so.1*) ;; *) fail "control: '=> not found' is not named: $msg";; esac
printf '\tlinux-vdso.so.1 (0x00007ffd00000000)\n\tlibother.so.1 => /elsewhere/libother.so.1 (0x00007f0000000000)\n' \
  > "$WORK/resolve-control.txt"
if msg=$(unresolved "$WORK/resolve-control.txt" "$P" 2>&1); then fail "control: a library outside the package was accepted"; fi
case $msg in *libother.so.1*) ;; *) fail "control: the outside library is not named: $msg";; esac
printf '\tlinux-vdso.so.1 (0x00007ffd00000000)\n\tlibm.so.6 => %s/lib/libm.so.6 (0x00007f0000000000)\n\t%s/lib/ld-linux-x86-64.so.2 (0x00007f0000001000)\n' \
  "$P" "$P" > "$WORK/resolve-control.txt"
unresolved "$WORK/resolve-control.txt" "$P"
pass "control: the library check refuses a '=> not found' line and a library outside the package"

# Every library the loader resolves lies inside the package.
for exe in umbravox umbravox-headless; do
  run "$P/lib/ld-linux-x86-64.so.2" --inhibit-cache --library-path "$P/lib" --list "$P/libexec/$exe" \
    > "$WORK/resolve-$exe.txt" || fail "$exe: loader --list"
  unresolved "$WORK/resolve-$exe.txt" "$P"
  if readelf -d "$P/libexec/$exe" | grep -Eq 'RPATH|RUNPATH'; then fail "$exe keeps a run path"; fi
  readelf -h "$P/libexec/$exe" | grep -q 'Machine:.*X86-64' || fail "$exe is not x86-64"
done
pass "libraries resolve inside the package only; no run path; x86-64"

# The hardening of the extracted executables equals the measurement made
# before archiving (section 2b), and HARDENING.txt states it.
for exe in umbravox umbravox-headless; do
  hardening "$P/libexec/$exe"
  { [ "$PIE" = "${H_PIE[$exe]}" ] && [ "$RELRO" = "${H_RELRO[$exe]}" ] && [ "$NX" = "${H_NX[$exe]}" ]; } \
    || fail "$exe: extracted executable is pie=$PIE relro=$RELRO nx=$NX, packaged as pie=${H_PIE[$exe]} relro=${H_RELRO[$exe]} nx=${H_NX[$exe]}"
  grep -qx "  libexec/$exe  *PIE: $PIE    RELRO: $RELRO    NX stack: $NX" "$P/share/doc/umbravox/HARDENING.txt" \
    || fail "HARDENING.txt does not state the measured state of $exe (pie=$PIE relro=$RELRO nx=$NX)"
done
pass "hardening measured again on the extracted executables with readelf: equal to the packaged measurement; HARDENING.txt states it"

# The strict profile refuses tooling subcommands (AT-10).
if run "$P/bin/umbravox" release-sbom-generate > "$WORK/refuse.txt" 2>&1; then
  fail "strict package runs a tooling subcommand"
fi
pass "tooling subcommand refused"

set +e
run "$P/bin/umbravox-headless" --no-such-option > "$WORK/headless.txt" 2>&1
rc=$?
set -e
[ "$rc" -eq 64 ] || fail "umbravox-headless unknown option exit $rc, want 64"
pass "headless refuses an unknown option"

# The package holds no data, keys or configuration.
if find "$P" -type f \( -name '*.store' -o -name 'config' -o -name '*.key' -o -name '*.pem' \) | grep -q .; then
  fail "package holds key, store or configuration files"
fi
pass "no key, store or configuration files"

# Review R08/R12 on the extracted package: the exact bytes that ship carry
# their provenance, bound to this build (commit, tree, dirty flag, target,
# profile, registry), read with the same code the host reads the archive
# with. Controls first, so the check cannot pass vacuously: the reader must
# refuse the package read as another build, a copy without a listed license
# text, and a copy whose SBOM was altered.
OTHER_COMMIT="0${COMMIT:1}"
[ "${COMMIT:0:1}" = 0 ] && OTHER_COMMIT="1${COMMIT:1}"
provenance_args "$OTHER_COMMIT"
if msg=$("$WORK/umbravox-vm" provenance verify --package "$P" "${PROV_ARGS[@]}" 2>&1); then fail "control: a package read as built from another commit passed"; fi
case $msg in *"built from commit"*) ;; *) fail "control: the refusal of another commit does not name it: $msg";; esac
provenance_args "$COMMIT"
[ -f "$P/share/doc/umbravox/licenses/LGPL-2.1.txt" ] || fail "control setup: LGPL-2.1.txt is not in the package (glibc is bundled)"
T="$WORK/tamper text"; rm -rf "$T"; cp -a "$P" "$T"
rm "$T/share/doc/umbravox/licenses/LGPL-2.1.txt"
if msg=$("$WORK/umbravox-vm" provenance verify --package "$T" "${PROV_ARGS[@]}" 2>&1); then fail "control: a package without a listed license text passed"; fi
case $msg in *"LGPL-2.1.txt is not in the package"*) ;; *) fail "control: the refusal of the missing text does not name it: $msg";; esac
T="$WORK/tamper sbom"; rm -rf "$T"; cp -a "$P" "$T"
printf '\n' >> "$T/share/doc/umbravox/sbom.cdx.json"
if msg=$("$WORK/umbravox-vm" provenance verify --package "$T" "${PROV_ARGS[@]}" 2>&1); then fail "control: a package with an altered SBOM passed"; fi
case $msg in *"SBOM sha256"*) ;; *) fail "control: the refusal of the altered SBOM does not name it: $msg";; esac
rm -rf "$WORK/tamper text" "$WORK/tamper sbom"
"$WORK/umbravox-vm" provenance verify --package "$P" "${PROV_ARGS[@]}" || fail "provenance: the extracted package's BUILD-INFO.json, SBOM, notices or license texts are not those of this build"
PROV_SBOM=$(sha256sum "$P/share/doc/umbravox/sbom.cdx.json" | cut -d' ' -f1)
PROV_NOTICES=$(sha256sum "$P/share/doc/umbravox/THIRD-PARTY-NOTICES.txt" | cut -d' ' -f1)
PROV_TEXTS=$(find "$P/share/doc/umbravox/licenses" -type f | wc -l)
pass "provenance: the extracted package names commit $COMMIT ($([ "$DIRTY" = 1 ] && echo dirty || echo clean) tree, $([ "$DIRTY" = 1 ] && echo "digest $DIRTY_DIGEST" || echo "no dirty digest")), target $TARGET, profile strict, registry $REG_REV; SBOM $PROV_SBOM; notices $PROV_NOTICES; $PROV_TEXTS license texts; refused as built from another commit, without a license text and with an altered SBOM"

# 6b. The launchers (owner decision REV-D4: review R09 and R10). Each is a
#     POSIX sh script that starts the bundled loader.
for exe in umbravox umbravox-headless; do
  [ "$(head -n 1 "$P/bin/$exe")" = "#!/bin/sh" ] || fail "$exe: launcher is not a #!/bin/sh script"
done

# R09: the package is found through the launcher's real path: a symbolic link
# with an absolute target, one with a relative target, a chain of two, a link
# to the bin directory itself, a moved copy of the package under a path with
# spaces, a link into it, and a relative path from inside the package.
L="$WORK/link dir"
R="$WORK/relo cated/moved pkg"
mkdir -p "$L" "$WORK/relo cated"
ln -s "$P/bin/umbravox" "$L/absolute"
ln -s absolute "$L/chain"
ln -s "$NAME/bin/umbravox-headless" "$X/relative"
ln -s "$P/bin" "$L/binlink"
cp -a "$P" "$R"
ln -s "../relo cated/moved pkg/bin/umbravox" "$L/to-moved"
for l in "$L/absolute" "$L/chain" "$L/binlink/umbravox" "$R/bin/umbravox" "$L/to-moved"; do
  [ -e "$l" ] || fail "launcher test setup: $l is missing"
  line=$(run "$l" --version) || fail "launcher through a symbolic link or a moved package: $l"
  [ "$line" = "$built_line" ] || fail "launcher $l reports: $line"
done
# The headless node has no --version: an unknown option gets its usage line and
# exit 64. $1 is the environment runner (run or launcher_env), $2 the launcher;
# the output is left in out, the exit status in rc, stderr in err.
headless_probe() {
  set +e
  out=$("$1" "$2" --no-such-option 2>"$WORK/probe.err")
  rc=$?
  set -e
  err=$(cat "$WORK/probe.err")
  [ "$rc" -eq 64 ] || fail "headless launcher $2: exit $rc, want 64"
  printf '%s%s' "$out" "$err" | grep -q 'usage: umbravox-headless' || fail "headless launcher $2: $out $err"
}
[ -e "$X/relative" ] || fail "launcher test setup: $X/relative is missing"
headless_probe run "$X/relative"
headless_probe run "$R/bin/umbravox-headless"
line=$(cd "$R/bin" && run ./umbravox --version) || fail "launcher by a relative path"
[ "$line" = "$built_line" ] || fail "relative launcher reports: $line"
pass "launcher starts through absolute, relative and chained symbolic links, a linked bin directory, a moved package under a path with spaces, and a relative path (both launchers)"

# R10: the loader takes nothing from the environment.
# Positive control: run directly, the bundled loader honours LD_* (the inert
# preload is warned about, the trace listing replaces the program, the debug
# lines name the libraries) -- so the launcher test below cannot pass vacuously.
control_out="$WORK/ld-control.out"; control_err="$WORK/ld-control.err"
env -i HOME=/nonexistent PATH=/run/current-system/sw/bin LD_PRELOAD=/nonexistent/inert.so \
  LD_DEBUG=libs LD_TRACE_LOADED_OBJECTS=1 LD_LIBRARY_PATH=/nonexistent/ldpath \
  "$P/lib/ld-linux-x86-64.so.2" --inhibit-cache --library-path "$P/lib" "$P/libexec/umbravox" --version \
  >"$control_out" 2>"$control_err" || { cat "$control_err" >&2; fail "control: bundled loader run directly"; }
grep -q '=>' "$control_out" || fail "control: LD_TRACE_LOADED_OBJECTS not honoured by the direct run"
grep -q 'find library=' "$control_err" || fail "control: LD_DEBUG not honoured by the direct run"
grep -q 'LD_PRELOAD' "$control_err" || fail "control: LD_PRELOAD not honoured by the direct run"
# LD_LIBRARY_PATH is not visible in that run: --library-path, which the launchers
# pass, overrides it (ld.so(8)). It is shown in a second run without that option:
# with only the variable naming lib/, the listing resolves every library from the
# package (a listing that does not -- found in the system, or not found -- is refused).
env -i HOME=/nonexistent PATH=/run/current-system/sw/bin LD_LIBRARY_PATH="$P/lib" \
  "$P/lib/ld-linux-x86-64.so.2" --inhibit-cache --list "$P/libexec/umbravox" > "$WORK/ldpath.out" \
  || fail "control: bundled loader run directly with LD_LIBRARY_PATH only"
if msg=$(unresolved "$WORK/ldpath.out" "$P" 2>&1); then :; else fail "control: LD_LIBRARY_PATH not honoured by the direct run: $msg"; fi
pass "control: without the launcher the bundled loader honours LD_PRELOAD, LD_DEBUG, LD_TRACE_LOADED_OBJECTS and LD_LIBRARY_PATH"

# Through the launchers, the bundled loader gets no LD_*: with LD_DEBUG=libs set
# it would print lines naming the package (the libraries it maps from its lib/
# and the program from its libexec/); none may appear. The package is reached
# under $P, or under $R for the moved copy ($L/to-moved); both lie under $WORK,
# so a line naming either tree is a leak. (The interpreter of the launcher
# itself, /bin/sh, is started by the system's loader with the user's
# environment before the launcher runs: its own start-up output names the
# system's store, never $WORK; it is not the launcher's and is not judged here.)
launcher_env() {
  env -i HOME=/nonexistent PATH=/run/current-system/sw/bin \
    LD_PRELOAD=/nonexistent/inert.so LD_LIBRARY_PATH=/nonexistent/ldpath \
    LD_AUDIT=/nonexistent/audit.so LD_DEBUG=libs LD_BIND_NOW=1 LD_VERBOSE=1 LD_WARN=1 \
    LD_=bare "LD_MULTI=two words" "$@"
}
for l in "$P/bin/umbravox" "$L/chain" "$L/to-moved"; do
  line=$(launcher_env "$l" --version 2>"$WORK/ld-launcher.err") || fail "launcher with LD_* set: $l"
  [ "$line" = "$built_line" ] || fail "launcher $l with LD_* set reports: $line"
  [ -z "$(grep -F -- "$WORK/" "$WORK/ld-launcher.err")" ] \
    || fail "launcher $l passed LD_* to the bundled loader: $(grep -F -- "$WORK/" "$WORK/ld-launcher.err" | head -n 3)"
done
headless_probe launcher_env "$P/bin/umbravox-headless"
[ -z "$(grep -F -- "$WORK/" "$WORK/probe.err")" ] || fail "headless launcher passed LD_* to the bundled loader: $err"
pass "launcher: with LD_PRELOAD, LD_LIBRARY_PATH, LD_AUDIT, LD_DEBUG etc. set, the bundled loader receives none (no debug line names the package; the program runs normally)"

# What the launcher hands on, measured directly: the shipped launcher file in
# a test package whose loader is a script that reports its arguments, every
# LD_* variable it sees and the rest of the environment. LD_TRACE_LOADED_OBJECTS
# is not set here: it stops the system's loader from running any script at all,
# the launcher's own interpreter included (the residual below).
F="$WORK/fake pkg"
mkdir -p "$F/bin" "$F/lib" "$F/libexec"
cp "$P/bin/umbravox" "$F/bin/umbravox"
echo dummy > "$F/libexec/umbravox"
cat > "$F/lib/ld-linux-x86-64.so.2" <<'EOF'
#!/bin/sh
echo "LOADER-REACHED"
for v in $(env | sed -n 's/^\(LD_[A-Za-z0-9_]*\)=.*/\1/p' | sort); do echo "LD-SEEN:$v"; done
echo "LOADER-KEEP:${UMBRAVOX_KEEP:-unset} HOME=${HOME:-unset}"
echo "LOADER-ARGS:$*"
EOF
chmod 0755 "$F/lib/ld-linux-x86-64.so.2"
mkdir -p "$WORK/debug" "$WORK/profile"
env -i HOME=/nonexistent PATH=/run/current-system/sw/bin UMBRAVOX_KEEP=yes \
  LD_PRELOAD=/nonexistent/inert.so LD_LIBRARY_PATH=/nonexistent/ldpath \
  LD_AUDIT=/nonexistent/audit.so LD_DEBUG=libs LD_DEBUG_OUTPUT="$WORK/debug/d" \
  LD_SHOW_AUXV=1 LD_BIND_NOW=1 LD_VERBOSE=1 LD_WARN=1 LD_PROFILE=libm.so.6 \
  LD_PROFILE_OUTPUT="$WORK/profile" LD_ORIGIN_PATH=/nonexistent LD_POINTER_GUARD=0 \
  LD_=bare "LD_MULTI=two words" "$F/bin/umbravox" --version "arg with space" > "$WORK/fake.out" 2>"$WORK/fake.err" \
  || { cat "$WORK/fake.err" >&2; fail "fake loader not reached through the launcher"; }
grep -qx 'LOADER-REACHED' "$WORK/fake.out" || fail "the launcher did not start the (fake) bundled loader"
[ -z "$(grep '^LD-SEEN:' "$WORK/fake.out")" ] || fail "launcher passed LD_* on: $(grep '^LD-SEEN:' "$WORK/fake.out" | tr '\n' ' ')"
grep -qx "LOADER-KEEP:yes HOME=/nonexistent" "$WORK/fake.out" || fail "launcher did not pass the rest of the environment on: $(grep LOADER-KEEP "$WORK/fake.out")"
grep -qx "LOADER-ARGS:--inhibit-cache --library-path $F/lib --argv0 $F/bin/umbravox $F/libexec/umbravox --version arg with space" "$WORK/fake.out" \
  || fail "launcher arguments: $(grep LOADER-ARGS "$WORK/fake.out")"
pass "launcher hands the bundled loader its fixed options, the program and the arguments, the rest of the environment, and no LD_* variable at all"

# 7. The stage record (JSON written by hand: every value is checked above).
#    The hardening record is keyed by the member name (libexec/<exe>), as the
#    host keys its own measurement of the archive; ValidateStage refuses a
#    record that lacks or contradicts it. The provenance record (review
#    R08/R12) is measured on the extracted package in section 6 and must
#    equal what the host measures on the archive.
# json_str escapes a value for a JSON string; a line break or tab may be in it.
json_str() {
  local s=$1
  s=${s//\\/\\\\}; s=${s//\"/\\\"}; s=${s//$'\n'/\\n}; s=${s//$'\t'/\\t}
  printf '%s' "$s"
}
json_bool() { [ "$1" = yes ] && echo true || echo false; }
# stage_record writes stage.json to stdout.
stage_record() {
  printf '{\n  "run_token": "%s",\n  "target": "%s",\n  "artifact": "%s",\n' "$TOKEN" "$TARGET" "$ARTIFACT"
  printf '  "version": "%s",\n  "profile": "strict",\n  "version_line": "%s",\n' "$VERSION" "$(json_str "${line%%$'\n'*}")"
  printf '  "smoke": "PASS",\n  "smoke_checks": ['
  sep=""
  for c in "${checks[@]}"; do printf '%s"%s"' "$sep" "$(json_str "$c")"; sep=", "; done
  printf '],\n  "hardening": {\n'
  sep=""
  for exe in umbravox umbravox-headless; do
    printf '%s    "libexec/%s": {"pie": %s, "relro": "%s", "nx": %s}' "$sep" "$exe" "$(json_bool "${H_PIE[$exe]}")" "${H_RELRO[$exe]}" "$(json_bool "${H_NX[$exe]}")"
    sep=$',\n'
  done
  printf '\n  },\n  "provenance": {\n    "sbom_sha256": "%s",\n    "notices_sha256": "%s",\n    "license_texts": %s\n  },\n  "toolchain": {\n' "$PROV_SBOM" "$PROV_NOTICES" "$PROV_TEXTS"
  printf '    "ghc": "%s",\n' "$TOOLCHAIN_GHC"
  printf '    "cabal": "%s",\n' "$TOOLCHAIN_CABAL"
  printf '    "gcc": "%s",\n' "$(json_str "$TOOLCHAIN_GCC")"
  printf '    "glibc": "%s",\n' "$(json_str "$TOOLCHAIN_GLIBC")"
  printf '    "vm_system": "%s"\n  }\n}\n' "$(json_str "$TOOLCHAIN_VM")"
}
stage_record > "$STAGE/$TARGET/stage.json"
echo "dist: staged $TARGET/$ARTIFACT ($(sha256sum "$STAGE/$TARGET/$ARTIFACT" | cut -d' ' -f1))"
