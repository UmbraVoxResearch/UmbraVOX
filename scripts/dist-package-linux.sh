#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
#
# dist-package-linux.sh — package the strict Linux x86-64 distributable
# (MVP-BUILD-01, UVS-BUILD-01). Runs INSIDE the dev VM only, as part of
# ./uv build; never on the host.
#
# usage: dist-package-linux.sh RUN_TOKEN SOURCE_DATE_EPOCH VERSION BUILDDIR STAGE_DIR
#
# Writes STAGE_DIR/linux-x86_64/<artifact> and stage.json. The package is
# then extracted into a fresh directory and the EXTRACTED bytes are smoke
# tested with an empty environment; stage.json records smoke=PASS only when
# every check passed. The host validates the stage again before dist/.
set -euo pipefail

[ $# -eq 5 ] || { echo "usage: $0 RUN_TOKEN SOURCE_DATE_EPOCH VERSION BUILDDIR STAGE_DIR" >&2; exit 2; }
TOKEN=$1 EPOCH=$2 VERSION=$3 BUILDDIR=$4 STAGE=$5
case "$TOKEN" in *[!0-9a-f]*|'') echo "bad run token" >&2; exit 2;; esac
case "$EPOCH" in *[!0-9]*|'') echo "bad SOURCE_DATE_EPOCH" >&2; exit 2;; esac
case "$VERSION" in v[0-9]*.[0-9]*.[0-9]*) ;; *) echo "bad version $VERSION" >&2; exit 2;; esac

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

# Nothing in the package may point back into the build machine's store.
for f in "$ROOT"/libexec/* "$ROOT"/lib/*; do
  chmod u+w "$f"
  case "$f" in */ld-linux-x86-64.so.2) continue;; esac
  patchelf --remove-rpath "$f"
done
strip "$ROOT"/libexec/*

# 3. Entry points: run through the bundled loader with only bundled libraries.
for exe in umbravox umbravox-headless; do
  cat > "$ROOT/bin/$exe" <<EOF
#!/bin/sh
# UmbraVOX $VERSION ($TARGET, strict profile): runs the bundled executable
# through the bundled glibc loader with only the bundled libraries.
here=\$(CDPATH= cd -- "\$(dirname -- "\$0")/.." && pwd -P) || exit 1
exec "\$here/lib/ld-linux-x86-64.so.2" --inhibit-cache --library-path "\$here/lib" \\
  --argv0 "\$0" "\$here/libexec/$exe" "\$@"
EOF
done

# 4. Documents.
cp "$SRC/LICENSE" "$SRC/NOTICE" "$ROOT/share/doc/umbravox/"
sed "s/@VERSION@/$VERSION/g; s/@NAME@/$NAME/g" "$SRC/packaging/linux-x86_64/INSTALL.txt" \
  > "$ROOT/share/doc/umbravox/INSTALL.txt"
cat > "$ROOT/share/doc/umbravox/STATUS.txt" <<EOF
UmbraVOX $VERSION, $TARGET, strict profile.

STATUS: UNSIGNED DEVELOPMENT BUILD. NOT A PRODUCTION RELEASE.

This package was produced by a normal ./uv build. It is not signed, not
authorised for publication and not reviewed for sensitive use. A
production release requires every acceptance gate, independent expert
review and the owner's authorisation of its exact SHA-256 digest
(doc/recovery/FINISH-PRODUCTION-MVP.md, T08).
EOF
{
  echo "Libraries bundled with UmbraVOX $VERSION ($TARGET), with their build origin."
  echo "Their licences: glibc (LGPL-2.1-or-later), GMP (LGPL-3.0-or-later or"
  echo "GPL-2.0-or-later), libffi (MIT) and others as named by the origin path."
  echo "Corresponding source: the nixpkgs revision pinned in flake.lock."
  echo
  sort -u "$WORK/libs.txt" | while read -r base origin; do
    printf '%s  %s  %s\n' "$(sha256sum "$ROOT/lib/$base" | cut -d' ' -f1)" "$base" "$origin"
  done
} > "$ROOT/share/doc/umbravox/BUNDLED-LIBRARIES.txt"

# 5. Deterministic archive.
find "$WORK/pkg" -type d -exec chmod 0755 {} +
find "$WORK/pkg" -type f -exec chmod 0644 {} +
chmod 0755 "$ROOT"/bin/* "$ROOT"/libexec/* "$ROOT/lib/ld-linux-x86-64.so.2"
mkdir -p "$STAGE/$TARGET"
tar --sort=name --mtime="@$EPOCH" --owner=0 --group=0 --numeric-owner \
    --format=gnu -C "$WORK/pkg" -cf - "$NAME" | gzip -n -9 > "$STAGE/$TARGET/$ARTIFACT"

# 6. Smoke test the exact archive bytes, extracted afresh, empty environment.
X="$WORK/extract"
mkdir -p "$X"
tar -C "$X" -xzf "$STAGE/$TARGET/$ARTIFACT"
P="$X/$NAME"
run() { env -i HOME=/nonexistent PATH=/run/current-system/sw/bin "$@"; }

line=$(run "$P/bin/umbravox" --version) || fail "extracted umbravox --version"
[ "$line" = "$built_line" ] || fail "extracted version line differs: $line (built: $built_line)"
case "$line" in *"profile=strict"*) pass "version: $line";; *) fail "not strict: $line";; esac

run "$P/bin/umbravox" --help > "$WORK/help.txt" || fail "umbravox --help"
grep -q "usage: umbravox" "$WORK/help.txt" && pass "help"

# Every library the loader resolves lies inside the package.
for exe in umbravox umbravox-headless; do
  run "$P/lib/ld-linux-x86-64.so.2" --inhibit-cache --library-path "$P/lib" --list "$P/libexec/$exe" \
    > "$WORK/resolve-$exe.txt" || fail "$exe: loader --list"
  outside=$(awk '/=>/ {print $3}' "$WORK/resolve-$exe.txt" | grep -v "^$P/lib/" || true)
  [ -z "$outside" ] || fail "$exe resolves libraries outside the package: $outside"
  if readelf -d "$P/libexec/$exe" | grep -Eq 'RPATH|RUNPATH'; then fail "$exe keeps a run path"; fi
  readelf -h "$P/libexec/$exe" | grep -q 'Machine:.*X86-64' || fail "$exe is not x86-64"
done
pass "libraries resolve inside the package only; no run path; x86-64"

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

# 7. The stage record (JSON written by hand: every value is checked above).
json_str() { printf '%s' "$1" | sed 's/\\/\\\\/g; s/"/\\"/g'; }
{
  printf '{\n  "run_token": "%s",\n  "target": "%s",\n  "artifact": "%s",\n' "$TOKEN" "$TARGET" "$ARTIFACT"
  printf '  "version": "%s",\n  "profile": "strict",\n  "version_line": "%s",\n' "$VERSION" "$(json_str "$line")"
  printf '  "smoke": "PASS",\n  "smoke_checks": ['
  sep=""
  for c in "${checks[@]}"; do printf '%s"%s"' "$sep" "$(json_str "$c")"; sep=", "; done
  printf '],\n  "toolchain": {\n'
  printf '    "ghc": "%s",\n' "$(ghc --numeric-version)"
  printf '    "cabal": "%s",\n' "$(cabal --numeric-version)"
  printf '    "gcc": "%s",\n' "$(json_str "$(gcc -dumpfullversion)")"
  printf '    "glibc": "%s",\n' "$(json_str "$(basename "$(dirname "$(dirname "$(readlink -f "$interp")")")")")"
  printf '    "vm_system": "%s"\n  }\n}\n' "$(json_str "$(readlink -f /run/current-system)")"
} > "$STAGE/$TARGET/stage.json"
echo "dist: staged $TARGET/$ARTIFACT ($(sha256sum "$STAGE/$TARGET/$ARTIFACT" | cut -d' ' -f1))"
