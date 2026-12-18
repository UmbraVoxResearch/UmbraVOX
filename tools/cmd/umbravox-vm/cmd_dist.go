// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/dist"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// distRun is one normal build's distributable job (MVP-BUILD-01): the
// registry, the source identity and the run token are fixed before the VM
// boots, so the guest's staged packages can be bound to this exact run.
type distRun struct {
	root    string
	reg     *dist.Registry
	src     dist.Source
	token   string
	version string
}

// distStageGuestDir is where the guest stages packages (the output share).
const distStageGuestDir = "/output/dist-stage"

// newDistRun loads the registry, reads the source identity and quarantines
// the previous dist/ so that no earlier generation can pass for this run's.
func newDistRun() (*distRun, error) {
	root, err := repo.Root()
	if err != nil {
		return nil, err
	}
	reg, err := dist.LoadRegistry(filepath.Join(root, dist.RegistryPath))
	if err != nil {
		return nil, err
	}
	src, err := dist.SourceIdentity(root)
	if err != nil {
		return nil, err
	}
	version := readVersion(root)
	if !strings.HasPrefix(version, "v") {
		return nil, fmt.Errorf("cannot read the version from src/UmbraVox/Version.hs (%q)", version)
	}
	token, err := dist.NewRunToken()
	if err != nil {
		return nil, err
	}
	if err := dist.Quarantine(root); err != nil {
		return nil, fmt.Errorf("quarantine previous dist/: %w", err)
	}
	return &distRun{root: root, reg: reg, src: src, token: token, version: version}, nil
}

// guestSteps returns the guest commands that build and stage every required
// target. A required target without a guest builder is an error: never an
// omission (UAT-33).
func (d *distRun) guestSteps() (string, error) {
	steps := []string{"rm -rf " + distStageGuestDir, "mkdir -p " + distStageGuestDir}
	built := map[string]bool{}
	for _, t := range d.reg.Required() {
		builder, ok := distGuestBuilders[t.Builder]
		if !ok {
			return "", fmt.Errorf("required target %s: builder %s has no guest step", t.ID, t.Builder)
		}
		if built[t.Builder] {
			continue
		}
		built[t.Builder] = true
		steps = append(steps, builder(d))
	}
	return strings.Join(steps, "\n"), nil
}

// distGuestBuilders maps registry builders to their guest commands.
var distGuestBuilders = map[string]func(*distRun) string{
	"dev-vm-linux-x86_64": func(d *distRun) string {
		return strictBuildStep + "\n" + fmt.Sprintf(
			"bash scripts/dist-package-linux.sh %s %d %s %s %s",
			d.token, d.src.CommitTime, d.version, strictProfileBuildDir, distStageGuestDir)
	},
}

// strictBuildStep builds the strict mvp-profile in its own build directory
// with the same flags as ./uv test secure-mvp-strict (so the two share one
// cache), with the zero-warning rule of cabalBuildStep.
const strictBuildStep = `strict_rc=0
cabal build all --enable-tests --builddir=` + strictProfileBuildDir + ` --constraint='UmbraVox +mvp-profile' > /output/cabal-build-strict.log 2>&1 || strict_rc=$?
tail -n 20 /output/cabal-build-strict.log
if [ "$strict_rc" -ne 0 ]; then
  echo "=== strict profile build failed (exit $strict_rc); error blocks of /output/cabal-build-strict.log follow ==="
  awk '/(^|[^A-Za-z])error[:]|[Ee]rror: \[|^cabal: / { n = 30 } n > 0 { print FNR ": " $0; n-- }' /output/cabal-build-strict.log
  exit "$strict_rc"
fi
strict_warn=$(grep -c 'warning: \[' /output/cabal-build-strict.log || true)
if [ "$strict_warn" -ne 0 ]; then
  echo "=== $strict_warn compiler warning(s) in the strict profile build (zero-warning rule) ==="
  awk '/warning: \[/ { n = 12 } n > 0 { print FNR ": " $0; n-- }' /output/cabal-build-strict.log
  exit 1
fi`

// finish validates the staged packages of this run and finalises dist/.
// Any failure leaves no dist/ (the previous one was quarantined).
func (d *distRun) finish() error {
	now, err := dist.SourceIdentity(d.root)
	if err != nil {
		return err
	}
	if now.Commit != d.src.Commit || now.Dirty != d.src.Dirty || now.DirtyDigest != d.src.DirtyDigest {
		return fmt.Errorf("the source changed during the build (commit %s -> %s); dist/ not written", d.src.Commit, now.Commit)
	}
	stage := filepath.Join(d.root, "build", "vm-output", "dist-stage")
	arts, err := dist.ValidateStage(stage, d.reg, d.token, d.version)
	if err != nil {
		return err
	}
	m := dist.NewManifest(d.token, d.version, d.src, d.reg)
	if err := dist.Finalize(d.root, m, arts); err != nil {
		return err
	}
	if _, err := dist.Verify(d.root, d.reg, d.src); err != nil {
		os.RemoveAll(filepath.Join(d.root, "dist"))
		return fmt.Errorf("finalised dist/ failed verification (removed): %w", err)
	}
	for _, a := range arts {
		log.OK(tag, fmt.Sprintf("dist/%s  %s  (%s)", a.Path, a.SHA256, a.VersionLine))
	}
	if d.src.Dirty {
		log.Warn(tag, "dist/ was built from a dirty working tree (recorded in BUILD-MANIFEST.json)")
	}
	log.Info(tag, "dist/ status: "+dist.Status+" (research targets listed, not built: "+
		strings.Join(d.reg.Research(), ", ")+")")
	return nil
}

// runCheckDist is `./uv check dist`: dist/ must be the complete, untampered
// output of a build of the current checkout and registry.
func runCheckDist() int {
	root, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	reg, err := dist.LoadRegistry(filepath.Join(root, dist.RegistryPath))
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	src, err := dist.SourceIdentity(root)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	m, err := dist.Verify(root, reg, src)
	if err != nil {
		log.Fail(tag, "dist: "+err.Error())
		return 1
	}
	for _, a := range m.Targets {
		log.OK(tag, fmt.Sprintf("dist/%s %s", a.Path, a.SHA256))
	}
	log.OK(tag, fmt.Sprintf("dist: run %s of %s, %d required target(s), status %s", m.RunToken, m.Source.Commit, len(m.Targets), m.Status))
	return 0
}
