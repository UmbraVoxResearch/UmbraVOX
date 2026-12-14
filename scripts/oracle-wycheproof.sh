#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
#
# UVX-SEC-001: oracle assurance gate for the vendored liboqs Wycheproof harness.
#
# This script runs INSIDE the development VM (`./uv check oracle-assurance`),
# from the repository root.  It is never run on the host and it downloads
# nothing: the vendored liboqs tree and the pinned Wycheproof corpus are the
# only inputs.
#
#   1. verify the vendored liboqs tree against contrib/oracles/liboqs-MANIFEST.sha256
#   2. verify the pinned Wycheproof corpus against its SHA256SUMS
#   3. build liboqs and the two vector programs in four configurations:
#      debug (unoptimized, assertions active), release (liboqs' optimized
#      default), asan (AddressSanitizer + UndefinedBehaviorSanitizer +
#      LeakSanitizer), ubsan (UndefinedBehaviorSanitizer alone)
#   4. build the fault-injection controls (with and without sanitizers)
#   5. run the harness regression tests under python3 and under python3 -O,
#      including the real fault-injection controls
#   6. run the complete pinned corpus against every build
#
# The exit status is non-zero on ANY failure: a vector failure, a sanitizer
# finding, a timeout, a missing binary, a disabled mandatory algorithm, an
# unexpected skip, or an integrity mismatch.  Sanitizer options are never
# relaxed here; wycheproof_outcome.py sets them for every child process.
#
# Usage (inside the VM):  bash scripts/oracle-wycheproof.sh [--build-only]
# Environment: OQS_WYCHEPROOF_KINDS (default "debug release asan ubsan"),
#              OQS_WYCHEPROOF_JOBS (default 2), UMBRAVOX_SOURCE_REVISION
#              (required: the revision under test; ./uv check oracle-assurance
#              records it, marking uncommitted trees "+dirty")

set -euo pipefail

cd "$(dirname "$0")/.."
ROOT=$PWD
LIBOQS=contrib/oracles/src/liboqs
HARNESS=$LIBOQS/tests
VECTORS=contrib/oracles/vectors/wycheproof/032b56abd1368843e4def50b4975032ec1ec7ba4
BUILDS=build/oracle-liboqs
OUT=build/oracle-assurance
# Only the six mandatory algorithms are compiled in (UVX-SEC-001 section 3).
ALGS="KEM_ml_kem_512;KEM_ml_kem_768;KEM_ml_kem_1024;SIG_ml_dsa_44;SIG_ml_dsa_65;SIG_ml_dsa_87"
JOBS=${OQS_WYCHEPROOF_JOBS:-2}
KINDS=${OQS_WYCHEPROOF_KINDS:-debug release asan ubsan}
BUILD_ONLY=0
if [ "${1:-}" = "--build-only" ]; then
	BUILD_ONLY=1
	shift
fi
if [ "$#" -ne 0 ]; then
	echo "oracle-assurance: unknown argument: $*" >&2
	exit 2
fi
# The source disk carries no .git: the caller states the revision under test.
# Evidence without a source revision is not evidence.
SOURCE_REVISION=${UMBRAVOX_SOURCE_REVISION:-}
case $SOURCE_REVISION in
""|unavailable)
	echo "oracle-assurance: FAIL: UMBRAVOX_SOURCE_REVISION does not name the revision under test (run this gate through ./uv check oracle-assurance)" >&2
	exit 1
	;;
esac
export OQS_WYCHEPROOF_SOURCE_REVISION=$SOURCE_REVISION
echo "oracle-assurance: source revision: $SOURCE_REVISION"

# The reports and the per-vector evidence (algorithm, operation, vector id,
# build, source revision) are kept with the run: they go to the 9p output
# share when the VM has one, so they survive the VM.  Nothing here can change
# the verdict.
publish() {
	local dest=${UMBRAVOX_ORACLE_EVIDENCE_DIR:-/output/oracle-assurance}
	if [ -d /output ] && mkdir -p "$dest" 2>/dev/null && [ -w "$dest" ]; then
		rm -f "$dest"/*.json "$dest"/*.jsonl "$dest"/*.log
		cp -f "$OUT"/*.json "$OUT"/*.jsonl "$OUT"/*.log "$dest"/ 2>/dev/null
		echo "oracle-assurance: reports and evidence kept in $dest"
	else
		echo "oracle-assurance: NOTE: no writable output share; the reports stay in $OUT"
	fi
	return 0
}
fail() {
	echo "oracle-assurance: FAIL: $*" >&2
	publish
	exit 1
}
# set -e stops at the first failing command; say which one it was.
trap 'echo "oracle-assurance: FAIL: unexpected failure at line $LINENO: ${BASH_COMMAND}" >&2; publish' ERR
step() {
	echo
	echo "=== oracle-assurance: $* ==="
}

# fail if a listed file is missing or altered, or if the tree holds a file the
# listing does not name.  $3 counts files that are not expected to be listed;
# $4 is the directory the listing's names are relative to ("" = repository root).
check_listing() {
	local listing=$1 dir=$2 unlisted=$3 base=${4:-} listed present
	listed=$(grep -c . "$listing")
	present=$(find "$dir" -type f | wc -l)
	if [ "$listed" -ne $((present - unlisted)) ]; then
		fail "$listing names $listed files but $dir holds $present ($unlisted not listed)"
	fi
	if [ -z "$base" ]; then
		sha256sum -c --quiet "$listing" || fail "$listing does not match the tree"
	else
		(cd "$base" && sha256sum -c --quiet "$(basename "$listing")") ||
			fail "$listing does not match the tree"
	fi
}

step "tools"
for tool in cmake make cc python3 sha256sum find; do
	command -v "$tool" >/dev/null 2>&1 || fail "$tool is not available in this VM"
done
python3 --version
cmake --version | head -1
cc --version | head -1

step "vendored liboqs integrity (contrib/oracles/liboqs-MANIFEST.sha256)"
check_listing contrib/oracles/liboqs-MANIFEST.sha256 "$LIBOQS" 0
echo "liboqs tree matches the manifest"

step "pinned Wycheproof corpus integrity ($VECTORS/SHA256SUMS)"
check_listing "$VECTORS/SHA256SUMS" "$VECTORS" 1 "$VECTORS"
echo "corpus matches SHA256SUMS"

# liboqs' distributable default turns on run-time-dispatched x86_64 variants
# of SHA3 and ML-KEM, compiled with AVX2/BMI2 and chosen by a CPUID probe at run
# time, and it forces the SHA3 AVX2 variant on (alg_support.cmake sets it
# unconditionally), so no option can switch it off in that mode.  The oracle
# must be the same generic C on every host: the non-distributable build is used
# with liboqs' CPU detection pinned off for every extension its detector knows
# and no optimisation target, so the x86-64 baseline is compiled and nothing
# else.  configure() checks the result.
GENERIC=(
	-DOQS_DIST_BUILD:BOOL=OFF
	-DOQS_OPT_TARGET:STRING=generic
	-DOQS_USE_ADX_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_AES_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_AVX_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_AVX2_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_AVX512BW_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_AVX512DQ_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_AVX512F_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_BMI1_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_BMI2_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_FMA_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_PCLMULQDQ_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_POPCNT_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_SSE_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_SSE2_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_SSE3_INSTRUCTIONS:BOOL=OFF
	-DOQS_USE_VPCLMULQDQ_INSTRUCTIONS:BOOL=OFF
)

configure() {
	local kind=$1 dir=$BUILDS/$1
	shift
	local extra=("$@")
	rm -rf "$dir"
	cmake -S "$LIBOQS" -B "$dir" \
		-DBUILD_SHARED_LIBS=OFF \
		-DOQS_BUILD_ONLY_LIB=OFF \
		-DOQS_USE_OPENSSL=OFF \
		-DOQS_MINIMAL_BUILD="$ALGS" \
		"${extra[@]}" "${GENERIC[@]}" >"$OUT/configure-$kind.log" 2>&1 || {
		tail -40 "$OUT/configure-$kind.log"
		fail "cmake configuration failed for $kind"
	}
	cmake --build "$dir" --target vectors_kem vectors_sig -j "$JOBS" >"$OUT/build-$kind.log" 2>&1 || {
		grep -nE "error|warning" "$OUT/build-$kind.log" | head -60
		tail -30 "$OUT/build-$kind.log"
		fail "build failed for $kind"
	}
	# A compiler warning in code we maintain is a defect, not noise.
	if grep -nE "oqsvec|vectors_kem|vectors_sig" "$OUT/build-$kind.log" | grep -qi "warning"; then
		grep -nE "oqsvec|vectors_kem|vectors_sig" "$OUT/build-$kind.log" | grep -i warning | head -40
		fail "compiler warnings in the vector programs ($kind)"
	fi
	for program in vectors_kem vectors_sig; do
		[ -x "$dir/tests/$program" ] || fail "$kind build did not produce $program"
	done
	# Exactly the six mandatory algorithms may be enabled, and the build must
	# not depend on the build host's CPU: every host has to build the same
	# oracle.  Only the generic C implementations may be compiled: no -march
	# flag, no CPU-extension instruction set, no run-time CPU dispatch (see
	# GENERIC above).
	local extensions flags specific
	extensions=$(grep -hoE '^#define (OQS_USE_[A-Z0-9_]+_INSTRUCTIONS|OQS_USE_SHA3_AVX512VL|OQS_ENABLE_[A-Za-z0-9_]*(x86_64|avx2|avx512|aesni)[A-Za-z0-9_]*)' \
		"$dir/include/oqs/oqsconfig.h" || true)
	[ -z "$extensions" ] || fail "$kind enables CPU extensions or dispatch: $extensions"
	# Every compilation unit of the build tree: the library, the generic
	# implementations and the two vector programs.
	flags=$(grep -rhE --include=flags.make -- '^C_(FLAGS|DEFINES) = ' "$dir" || true)
	[ -n "$flags" ] || fail "$kind holds no compiler flags (no flags.make found)"
	# (no match is the wanted outcome, so the pipeline may fail)
	specific=$( { grep -oE -- '-march=[^ ]+|-m(avx|aes|pclmul|bmi|sse|sha|vaes|gfni|adx|rdrnd|rdseed)[0-9a-z]*(=[^ ]*)?' <<<"$flags" || true; } | sort -u | tr '\n' ' ')
	[ -z "$specific" ] || fail "$kind compiles for a specific CPU: $specific"
	local enabled alg_name unexpected
	enabled=$(grep -hoE '^#define OQS_ENABLE_(KEM|SIG)_[A-Za-z0-9_]+' "$dir/include/oqs/oqsconfig.h" |
		sed -E 's/^#define //' | sort)
	for alg_name in ${ALGS//;/ }; do
		grep -qx "OQS_ENABLE_$alg_name" <<<"$enabled" ||
			fail "$kind does not enable the mandatory algorithm $alg_name"
	done
	unexpected=$(grep -vxE 'OQS_ENABLE_(KEM_ML_KEM|KEM_ml_kem_512|KEM_ml_kem_768|KEM_ml_kem_1024|SIG_ML_DSA|SIG_ml_dsa_44|SIG_ml_dsa_65|SIG_ml_dsa_87)' <<<"$enabled" || true)
	[ -z "$unexpected" ] || fail "$kind enables unexpected algorithms: $unexpected"
	echo "$kind: enabled algorithms: $(tr '\n' ' ' <<<"$enabled")"
}

mkdir -p "$OUT"
# Everything this run writes stays inside the project (AGENTS.md: zero writes
# outside the project directory), and no byte-code files appear in the
# vendored tree (its file count is part of the manifest check above).
mkdir -p "$OUT/tmp"
export TMPDIR=$ROOT/$OUT/tmp
export PYTHONDONTWRITEBYTECODE=1

step "building liboqs and the vector programs"
for kind in $KINDS; do
	case $kind in
	debug) configure debug -DCMAKE_BUILD_TYPE=Debug ;;
	release) configure release -DCMAKE_BUILD_TYPE=Release ;;
	asan)
		configure asan -DCMAKE_BUILD_TYPE=Debug \
			-DCMAKE_C_FLAGS="-fsanitize=address,undefined -fno-sanitize-recover=undefined -fno-omit-frame-pointer"
		;;
	ubsan)
		configure ubsan -DCMAKE_BUILD_TYPE=RelWithDebInfo \
			-DCMAKE_C_FLAGS="-fsanitize=undefined -fno-sanitize-recover=undefined -fno-omit-frame-pointer"
		;;
	*) fail "unknown build kind $kind" ;;
	esac
	echo "$kind: $(grep -E '^CMAKE_BUILD_TYPE:' "$BUILDS/$kind/CMakeCache.txt" | cut -d= -f2) build," \
		"C flags:$(grep -E '^C_FLAGS = ' "$BUILDS/$kind/src/CMakeFiles/oqs.dir/flags.make" | cut -d= -f2-)"
	# The optimisation the kind stands for must really be in effect: the
	# unoptimised builds keep the library's assertions, the optimised ones
	# define NDEBUG.
	case $kind in
	debug | asan)
		grep -E '^C_FLAGS = ' "$BUILDS/$kind/src/CMakeFiles/oqs.dir/flags.make" |
			grep -q -- '-DNDEBUG' && fail "$kind is compiled with NDEBUG: no assertion is active"
		grep -E '^C_FLAGS = ' "$BUILDS/$kind/src/CMakeFiles/oqs.dir/flags.make" |
			grep -qE -- '-O[0-3s]' && fail "$kind is optimised: $kind must be unoptimised"
		;;
	release | ubsan)
		grep -E '^C_FLAGS = ' "$BUILDS/$kind/src/CMakeFiles/oqs.dir/flags.make" |
			grep -q -- '-DNDEBUG' || fail "$kind is not compiled with NDEBUG"
		;;
	esac
	echo "$kind: build log holds $(grep -ciE '\bwarning\b' "$OUT/build-$kind.log") compiler warnings in liboqs itself"
	echo "$kind: SHA-256 of the vector programs:"
	(cd "$BUILDS/$kind/tests" && sha256sum vectors_kem vectors_sig | sed 's/^/    /')
done

if [ "$BUILD_ONLY" -eq 1 ]; then
	echo "oracle-assurance: builds complete (--build-only)"
	exit 0
fi

step "fault-injection controls (real sanitizer output, with and without sanitizers)"
FAULT=$OUT/fault
mkdir -p "$FAULT"
for kind in asan plain; do
	flags=()
	if [ "$kind" = asan ]; then
		# shellcheck disable=SC2054 # the commas are part of one compiler flag
		flags=(-fsanitize=address,undefined -fno-sanitize-recover=undefined -fno-omit-frame-pointer)
	fi
	if ! cc -std=c11 -Wall -Wextra -Werror -O1 -g "${flags[@]}" -o "$FAULT/oqsvec_fault-$kind" \
		contrib/oracles/fault-injection/oqsvec_fault.c >"$OUT/fault-build-$kind.log" 2>&1; then
		cat "$OUT/fault-build-$kind.log"
		fail "the fault-injection control ($kind) did not compile"
	fi
done

step "harness regression tests (subprocess doubles, judge logic, native integration, fault controls)"
for kind in $KINDS; do
	for opt in "" "-O"; do
		tag=$kind${opt:+-O}
		echo "--- selftest: build=$kind python3 ${opt:-(default)}"
		# The complete output is kept; the verdict line is printed.  The
		# selftest exits non-zero on a failure AND on a skipped test.
		if ! python3 -B $opt "$HARNESS/wycheproof_outcome_selftest.py" \
			--build-dir "$BUILDS/$kind/tests" --vectors-dir "$VECTORS" --label "$kind" \
			--fault-dir "$FAULT" >"$OUT/selftest-$tag.log" 2>&1; then
			grep -vE ' \.\.\. ok$' "$OUT/selftest-$tag.log" | tail -80
			fail "harness regression tests failed (build=$kind, python3 ${opt:-default}); log: $OUT/selftest-$tag.log"
		fi
		tail -1 "$OUT/selftest-$tag.log"
		grep -q "skipped=0 -> PASS" "$OUT/selftest-$tag.log" ||
			fail "harness regression tests did not run completely (build=$kind, python3 ${opt:-default})"
	done
done

# accepted_report REPORT: the run's JSON report confirms an exit status 4 (a
# status alone is never a verdict): status PASS_WITH_ACCEPTED_DEVIATIONS,
# nothing failed, skipped or unsupported, every deviation carries an owner
# decision and a warning, and the report lists the warnings.  Prints them.
accepted_report() {
	python3 -B -I - "$1" <<'PY'
import json, sys
with open(sys.argv[1]) as handle:
    report = json.load(handle)
totals = report["totals"]
records = [r for item in report["files"] for r in item["deviation_records"]]
ok = (report["status"] == "PASS_WITH_ACCEPTED_DEVIATIONS"
      and totals["failed"] == 0 and totals["skipped"] == 0 and totals["unsupported"] == 0
      and totals["deviations"] == len(records) > 0
      and all(r.get("decision") and r.get("warning") for r in records)
      and sorted({r["warning"] for r in records}) == report["warnings"]
      and not report["unused_deviations"] and report["fatal"] is None)
for warning in report.get("warnings", []):
    print(warning)
sys.exit(0 if ok else 1)
PY
}

step "complete pinned Wycheproof corpus"
status=0
warned=""
for kind in $KINDS; do
	echo "--- corpus: build=$kind"
	# (set -e must not end the run before the status is read)
	rc=0
	python3 -B "$HARNESS/wycheproof_outcome.py" \
		--build-dir "$BUILDS/$kind/tests" --vectors-dir "$VECTORS" --label "$kind" \
		--report "$OUT/$kind.json" --evidence "$OUT/$kind.jsonl" \
		--source-revision "$SOURCE_REVISION" >"$OUT/$kind.log" || rc=$?
	case $rc in
	0) ;;
	4)
		# Every deviation shown is accepted by an owner decision (D1 of
		# 2026-12-14): reported, never a pass, and its warning is printed.
		grep -aE '^(DEVIATIONS|  UVX-)' "$OUT/$kind.log" | head -20
		if accepted_report "$OUT/$kind.json"; then
			echo "oracle-assurance: corpus run for build=$kind shows only ACCEPTED DEVIATIONS (owner decision; not passes; report: $OUT/$kind.json)"
			warned="$OUT/$kind.json"
		else
			echo "oracle-assurance: corpus run for build=$kind exited 4 but its report does not confirm accepted deviations (report: $OUT/$kind.json)"
			status=1
		fi
		;;
	3)
		# Documented deviations are open findings.  Nothing here can turn them
		# into a pass: they are resolved in the source (DEVIATIONS), or they
		# stay red.
		grep -aE '^(DEVIATIONS|  UVX-|STALE)' "$OUT/$kind.log" | head -40
		echo "oracle-assurance: corpus run for build=$kind shows DOCUMENTED DEVIATIONS (open findings, never a pass; report: $OUT/$kind.json)"
		status=1
		;;
	*)
		echo "oracle-assurance: corpus run FAILED for build=$kind (exit $rc; report: $OUT/$kind.json)"
		status=1
		;;
	esac
done
[ "$status" -eq 0 ] || fail "one or more corpus runs failed"

publish
echo
if [ -n "$warned" ]; then
	# Printed last, so that it is the end of the gate output.
	python3 -B -I -c 'import json,sys; [print(w) for w in json.load(open(sys.argv[1]))["warnings"]]' \
		"$warned"
	echo "oracle-assurance: PASS WITH ACCEPTED DEVIATIONS (builds: $KINDS; deviations are not passes)"
else
	echo "oracle-assurance: PASS (builds: $KINDS)"
fi
