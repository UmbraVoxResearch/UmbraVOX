// SPDX-License-Identifier: Apache-2.0
package dist

import (
	"fmt"
	"regexp"
	"strings"
)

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

// PackagingStep is the guest command that packages the strict profile of
// buildDir with scripts/dist-package-linux.sh and stages the result under
// stageDir. The package's BUILD-INFO.json (review R08) is bound to the
// source identity and the registry of the run, so the guest gets them as
// arguments; every argument is a single shell word of a closed character
// set, or the step is not built.
func PackagingStep(token, stageDir string, epoch int64, version, buildDir string, src Source, reg *Registry) (string, error) {
	dirty := "0"
	if src.Dirty {
		dirty = "1"
	}
	args := []string{"bash", "scripts/dist-package-linux.sh", token, fmt.Sprint(epoch), version, buildDir, stageDir,
		"--commit", src.Commit, "--tree", src.Tree, "--dirty", dirty, "--dirty-digest", src.DirtyDigest,
		"--commit-time", fmt.Sprint(src.CommitTime), "--registry-revision", reg.Revision, "--registry-sha256", reg.SHA256}
	words := make([]string, len(args))
	for i, a := range args {
		w, err := shellArg(a)
		if err != nil {
			return "", fmt.Errorf("packaging step: %w", err)
		}
		words[i] = w
	}
	return strings.Join(words, " "), nil
}

// shellWord is a word the guest shell reads as one argument: no quoting
// needed, nothing it would expand.
var shellWord = regexp.MustCompile(`^[A-Za-z0-9_./:=+-]*$`)

// shellArg renders one argument for a bash command line: a plain word is
// written as is, the empty word as ” (an empty string in a joined command
// would otherwise vanish and the next flag would become the value), and
// anything else is refused rather than quoted: the caller's arguments are
// identities and digests, and one that needs quoting is not what it claims.
func shellArg(a string) (string, error) {
	if a == "" {
		return "''", nil
	}
	if !shellWord.MatchString(a) {
		return "", fmt.Errorf("argument %q is not a plain shell word", a)
	}
	return a, nil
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
func ReproGuestSteps(token, buildDir string, src Source, reg *Registry, epoch int64, version string) (string, error) {
	pack, err := PackagingStep(token, ReproStageGuestDir, epoch, version, buildDir, src, reg)
	if err != nil {
		return "", err
	}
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
`, ReproStageGuestDir) + pack + "\n", nil
}
