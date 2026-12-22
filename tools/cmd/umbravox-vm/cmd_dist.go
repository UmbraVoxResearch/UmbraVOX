// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/dist"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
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
	steps := []string{"rm -rf " + dist.StageGuestDir, "mkdir -p " + dist.StageGuestDir}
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
		step, err := builder(d)
		if err != nil {
			return "", fmt.Errorf("required target %s: %w", t.ID, err)
		}
		steps = append(steps, step)
	}
	return strings.Join(steps, "\n"), nil
}

// distGuestBuilders maps registry builders to their guest commands.
var distGuestBuilders = map[string]func(*distRun) (string, error){
	"dev-vm-linux-x86_64": func(d *distRun) (string, error) {
		pack, err := dist.PackagingStep(d.token, dist.StageGuestDir, d.src.CommitTime, d.version, dist.StrictProfileBuildDir, d.src, d.reg)
		if err != nil {
			return "", err
		}
		return strictBuildStep + "\n" + pack, nil
	},
}

// strictBuildStep builds the strict mvp-profile in the build directory of
// ./uv test secure-mvp-strict (so the two share one cache).
var strictBuildStep = dist.StrictBuildStep(dist.StrictProfileBuildDir, dist.StrictBuildLog)

// runDist handles: uv dist reproducible
func runDist(args []string) int {
	if len(args) != 1 || args[0] != "reproducible" {
		log.Fail(tag, "usage: uv dist reproducible (a second, clean build of this tree in the VM must reproduce dist/ byte for byte)")
		return 2
	}
	return runDistReproducible()
}

// runDistReproducible is `./uv dist reproducible` (UVS-BUILD-01, UAT-32):
// a second build of the same tree in the dev VM, in a fresh build
// directory, must stage packages byte-equal to dist/. dist/ must first be
// the verified output of a build of this checkout. The verdict is written
// to build/dist-reproducibility/<manifest sha256>.json, bound to the exact
// dist/ manifest; the exit status is 0 only when every package is equal.
// Nothing here signs, tags or publishes: the status of dist/ does not change.
func runDistReproducible() int {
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
		log.Fail(tag, "dist/: "+err.Error()+" (run ./uv build first)")
		return 1
	}
	digest, err := dist.ManifestDigest(root)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	version := readVersion(root)
	if !strings.HasPrefix(version, "v") {
		log.Fail(tag, fmt.Sprintf("cannot read the version from src/UmbraVox/Version.hs (%q)", version))
		return 1
	}
	token, err := dist.NewRunToken()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	buildDir := dist.ReproBuildDir(token)
	for _, a := range m.Targets {
		log.Info(tag, fmt.Sprintf("dist/%s  %s  (run %s)", a.Path, a.SHA256, m.RunToken))
	}
	log.Info(tag, fmt.Sprintf("second build: run %s, fresh build directory %s, dev VM", token, buildDir))
	steps, err := dist.ReproGuestSteps(token, buildDir, src, reg, src.CommitTime, version)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	code := execInVM(steps, qemu.ProfileDev, 120*time.Minute)
	if code != 0 {
		log.Fail(tag, "the second build failed; no reproducibility record written")
		return 1
	}
	now, err := dist.SourceIdentity(root)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	if now.Commit != src.Commit || now.Dirty != src.Dirty || now.DirtyDigest != src.DirtyDigest {
		log.Fail(tag, fmt.Sprintf("the source changed during the second build (commit %s -> %s); no record written", src.Commit, now.Commit))
		return 1
	}
	logRel := "build/vm-output/" + dist.ReproBuildLog
	logPath := filepath.Join(root, filepath.FromSlash(logRel))
	compiled, err := dist.CleanBuildLog(logPath)
	if err != nil {
		log.Fail(tag, "second build: "+err.Error())
		return 1
	}
	stage := filepath.Join(root, "build", "vm-output", filepath.Base(dist.ReproStageGuestDir))
	second, err := dist.ValidateStage(stage, reg, token, version, src)
	if err != nil {
		log.Fail(tag, "second build: "+err.Error())
		return 1
	}
	// The second build's packages and log are kept beside the record, so a
	// difference can be examined without building again: build/vm-output/ is
	// replaced by the next VM run.
	keep := filepath.Join(root, filepath.FromSlash(dist.ReproDir), digest)
	if err := dist.KeepSecondBuild(root, digest, stage, second); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	keptLog := filepath.Join(keep, dist.ReproBuildLog)
	if err := dist.KeepFile(logPath, keptLog); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	keptRel, err := filepath.Rel(root, keptLog)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	rec, err := dist.NewReproRecord(m, digest, token, buildDir, filepath.ToSlash(keptRel), compiled, reg, second)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	p, err := dist.WriteReproRecord(root, rec)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	for _, t := range rec.Targets {
		a, _ := m.Artifact(t.Target)
		if t.Equal {
			log.OK(tag, fmt.Sprintf("%s  %s  (equal, %d modules compiled again)", t.Path, t.SHA256, compiled))
		} else {
			log.Fail(tag, fmt.Sprintf("%s: dist/ %s (%d bytes), second build %s (%+d bytes)", t.Path, t.SHA256, a.Size, t.SHA256Repro, t.SizeDiff))
		}
	}
	log.Info(tag, fmt.Sprintf("second build: %d modules compiled in %s; log %s; record %s", compiled, buildDir, keptLog, p))
	if rec.Status != dist.ReproReproducible {
		log.Fail(tag, fmt.Sprintf("dist/ is %s (manifest %s, run %s)", rec.Status, digest, m.RunToken))
		return 1
	}
	log.OK(tag, fmt.Sprintf("dist/ is REPRODUCIBLE: manifest %s, run %s, second build run %s", digest, m.RunToken, token))
	return 0
}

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
	arts, err := dist.ValidateStage(stage, d.reg, d.token, d.version, d.src)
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
