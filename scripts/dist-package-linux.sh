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

# 6. Smoke test the exact archive bytes, extracted afresh, empty environment,
#    under a path with spaces.
X="$WORK/ex tract"
mkdir -p "$X"
tar -C "$X" -xzf "$STAGE/$TARGET/$ARTIFACT"
P="$X/$NAME"
run() { env -i HOME=/nonexistent PATH=/run/current-system/sw/bin "$@"; }

line=$(run "$P/bin/umbravox" --version) || fail "extracted umbravox --version"
[ "$line" = "$built_line" ] || fail "extracted version line differs: $line (built: $built_line)"
case "$line" in *"profile=strict"*) pass "version: $line";; *) fail "not strict: $line";; esac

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
