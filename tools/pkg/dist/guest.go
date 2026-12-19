// SPDX-License-Identifier: Apache-2.0
package dist

import "fmt"

const (
	// StrictProfileBuildDir is the build directory of the strict mvp-profile
	// (shared by ./uv build and ./uv test secure-mvp-strict).
	StrictProfileBuildDir = "dist-newstyle/mvp-profile"
	// StrictBuildLog is the strict profile build's cabal log in the guest.
	StrictBuildLog = "/output/cabal-build-strict.log"
	// StageGuestDir is where a build stages its packages (the output share).
	StageGuestDir = "/output/dist-stage"
	// ReproStageGuestDir is where the second build stages its packages.
	ReproStageGuestDir = "/output/dist-stage-repro"
	// ReproBuildLog is the second build's cabal log (guest /output, host
	// build/vm-output).
	ReproBuildLog = "cabal-build-repro.log"
	// ReproMinFreeMB is the cache disk space a clean strict build needs.
	ReproMinFreeMB = 2560
)

// StrictBuildStep is the guest step that builds the strict mvp-profile in
// buildDir, with the same flags as ./uv test secure-mvp-strict and the
// zero-warning rule of the normal build; its full output is kept in log (a
// guest path). The reproducibility check uses it with a fresh directory.
func StrictBuildStep(buildDir, log string) string {
	return `strict_rc=0
cabal build all --enable-tests --builddir=` + buildDir + ` --constraint='UmbraVox +mvp-profile' > ` + log + ` 2>&1 || strict_rc=$?
tail -n 20 ` + log + `
if [ "$strict_rc" -ne 0 ]; then
  echo "=== strict profile build failed (exit $strict_rc); error blocks of ` + log + ` follow ==="
  awk '/(^|[^A-Za-z])error[:]|[Ee]rror: \[|^cabal: / { n = 30 } n > 0 { print FNR ": " $0; n-- }' ` + log + `
  exit "$strict_rc"
fi
strict_warn=$(grep -c 'warning: \[' ` + log + ` || true)
if [ "$strict_warn" -ne 0 ]; then
  echo "=== $strict_warn compiler warning(s) in the strict profile build (zero-warning rule) ==="
  awk '/warning: \[/ { n = 12 } n > 0 { print FNR ": " $0; n-- }' ` + log + `
  exit 1
fi`
}

// ReproBuildDir is the fresh build directory of the second build.
func ReproBuildDir(token string) string {
	return "dist-newstyle/mvp-profile-repro-" + token
}

// ReproGuestSteps is the guest command of the second build: it refuses an
// existing build directory (nothing of an earlier build may be reused),
// requires room on the cache disk, builds the strict profile from scratch
// with the same step as the first build, packages with the same script,
// and removes the build directory again whatever the outcome.
func ReproGuestSteps(token, buildDir string, epoch int64, version string) string {
	return "set -euo pipefail\n" + fmt.Sprintf(`if [ -e %[1]s ]; then
  echo "=== %[1]s exists: the second build must start from a fresh build directory ==="
  exit 1
fi
avail=$(df -BM --output=avail /cache | tail -n 1 | tr -dc 0-9)
if [ "$avail" -lt %[2]d ]; then
  echo "=== the cache disk has only ${avail}M free; a clean build needs %[2]dM ==="
  exit 1
fi
cleanup() { rm -rf %[1]s; }
trap cleanup EXIT
`, buildDir, ReproMinFreeMB) +
		StrictBuildStep(buildDir, "/output/"+ReproBuildLog) + fmt.Sprintf(`
rm -rf %[1]s
mkdir -p %[1]s
bash scripts/dist-package-linux.sh %[2]s %[3]d %[4]s %[5]s %[1]s
`, ReproStageGuestDir, token, epoch, version, buildDir)
}
