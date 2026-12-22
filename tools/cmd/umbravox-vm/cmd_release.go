// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/dist"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// runRelease handles: uv release [PLATFORM...] [--smoke TARGET] [--compliance]
func runRelease(args []string) int {
	if len(args) == 0 {
		printReleaseBlocked()
		return 0
	}

	// The secure-mvp release command is intentionally fail-closed: it can
	// only ever exit non-zero until every required gate exists and passes
	// for the exact candidate digest.  It is never a skip or a warning.
	if args[0] == "secure-mvp" {
		return secureMvpRelease()
	}

	if args[0] != "--smoke" && args[0] != "--compliance" {
		log.Fail(tag, "BLOCKED: application release packaging requires candidate-bound security and assurance gates")
		return 1
	}
	return releaseDiagnostic(args)
}

// releaseDiagnostic runs a legacy diagnostic flag, --smoke or --compliance.
func releaseDiagnostic(args []string) int {
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	switch {
	case args[0] == "--smoke" && len(args) == 2:
		return releaseSmoke(repoRoot, args[1])
	case args[0] == "--compliance" && len(args) == 1:
		return releaseCompliance(repoRoot)
	}
	return 2
}

func printReleaseBlocked() {
	fmt.Println("BLOCKED: candidate application release packaging not implemented")
	fmt.Println("The candidate gate is `./uv release secure-mvp`: it consumes dist/ (./uv build)")
	fmt.Println("and its reproducibility record (./uv dist reproducible) of this checkout.")
	fmt.Println("Legacy diagnostic flags only:")
	fmt.Println("Platforms: linux, windows, macos, bsd, freedos, source,")
	fmt.Println("           freebsd, openbsd, netbsd, illumos, arm64, appimage, all")
	fmt.Println("Flags:     --smoke <platform>  Run release smoke test")
	fmt.Println("           --compliance         SBOM/license/checksums")
}

// secureMvpRelease is `./uv release secure-mvp` (MVP-BUILD-01 item 6,
// UVS-BUILD-01): it consumes the validated distributable of THIS checkout,
// never an alternate packaging path, and fails closed in this order:
//
//  1. dist/ is the complete, untampered output of a build of this checkout
//     and registry (the verification of `./uv check dist`).
//  2. dist/ has a REPRODUCIBLE record bound to its exact manifest digest
//     (`./uv dist reproducible`); a missing, foreign or negative record
//     refuses the candidate.
//  3. The gates this tool cannot produce — the installed AT/UAT runs on the
//     exact bytes, the full test and check gates on this tree, a build on
//     an independent machine, the independent review and the owner's
//     authorization of the exact digest (T08, RELEASE-A, SIGN-01) — are
//     open until their reviewed evidence exists. Until then the gate is
//     BLOCKED and exits 1.
//
// Nothing here signs, tags, releases or publishes; dist/ stays
// UNSIGNED-DEVELOPMENT-NOT-PRODUCTION whatever this command prints.
func secureMvpRelease() int {
	root, reg, src, err := loadCheckout()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	m, digest, rec, err := recordedDist(root, reg, src)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	log.OK(tag, fmt.Sprintf("dist/ %s: run %s of %s (dirty=%v), %d required target(s), status %s",
		digest, m.RunToken, m.Source.Commit, m.Source.Dirty, len(m.Targets), m.Status))
	for _, a := range m.Targets {
		log.OK(tag, fmt.Sprintf("dist/%s  %s  %d bytes", a.Path, a.SHA256, a.Size))
	}
	if rec.Status != dist.ReproReproducible {
		refuseNotReproducible(rec)
		return 1
	}
	log.OK(tag, fmt.Sprintf("dist/ is reproducible in the dev VM (second build run %s, %d modules compiled in a fresh directory)",
		rec.ReproRunToken, rec.ReproCompiled))
	if rec.Source.Dirty {
		log.Warn(tag, "the candidate was built from a dirty working tree (recorded in BUILD-MANIFEST.json)")
	}
	printOpenReleaseItems(digest, m)
	return 1
}

// recordedDist returns the verified dist/ of this checkout and the
// reproducibility record bound to its manifest.
func recordedDist(root string, reg *dist.Registry, src dist.Source) (*dist.Manifest, string, *dist.ReproRecord, error) {
	m, err := dist.Verify(root, reg, src)
	if err != nil {
		return nil, "", nil, fmt.Errorf("no validated distributable: %v (./uv build produces dist/)", err)
	}
	digest, err := dist.ManifestDigest(root)
	if err != nil {
		return nil, "", nil, err
	}
	rec, err := dist.LoadReproRecord(root, digest)
	if err != nil {
		return nil, "", nil, fmt.Errorf("%v (./uv dist reproducible compares a second build with dist/)", err)
	}
	if err := rec.Binds(m, digest); err != nil {
		return nil, "", nil, fmt.Errorf("reproducibility record: %v", err)
	}
	return m, digest, rec, nil
}

func refuseNotReproducible(rec *dist.ReproRecord) {
	for _, t := range rec.Targets {
		if !t.Equal {
			log.Fail(tag, fmt.Sprintf("%s: dist/ %s, second build %s", t.Path, t.SHA256, t.SHA256Repro))
		}
	}
	log.Fail(tag, fmt.Sprintf("dist/ is NOT reproducible (record run %s): the candidate is refused", rec.ReproRunToken))
}

// printOpenReleaseItems ends the gate: what this tool cannot produce is open.
func printOpenReleaseItems(digest string, m *dist.Manifest) {
	log.Fail(tag, "BLOCKED: secure-mvp release gate is not satisfiable for this candidate")
	fmt.Printf("Candidate: manifest sha256 %s (%s, %s)\n", digest, m.Version, m.Source.Commit)
	fmt.Println("Open before a production MVP candidate can be released (none is produced by this tool):")
	fmt.Println("  1. An independent clean build of the same commit on an independent machine")
	fmt.Println("     with the same digests (UAT-32); the dev-VM record above is not independent.")
	fmt.Println("  2. Installed AT and UAT runs on the exact dist/ bytes, including the")
	fmt.Println("     installed strict client and the bootstrap/relay roles (UVS-09/10, UAT-01..33).")
	fmt.Println("  3. ./uv test (every shard), ./uv test secure-mvp-strict, ./uv check and")
	fmt.Println("     ./uv verify passing on this exact tree, recorded against this digest.")
	fmt.Println("  4. D06-C closure: AES-256-GCM and SHA-256 extraction chain reviewed; every")
	fmt.Println("     primitive on its approved provider with an independent oracle suite")
	fmt.Println("     (T09, T10, T13); no critical or high finding open.")
	fmt.Println("  5. Independent review closure (AT-12, charter stage 5) by qualified reviewers.")
	fmt.Println("  6. The owner's authorization of this exact digest (T08, RELEASE-A) and the")
	fmt.Println("     owner-held release signature (SIGN-01). This tool never signs, tags,")
	fmt.Println("     releases or publishes.")
}

// Legacy research packaging, not called by the recovery CLI.
func runReleaseLegacy(repoRoot string, args []string) int {
	// Map platforms to release-package.sh arguments
	platformMap := map[string]string{
		"linux":    "linux",
		"windows":  "windows-cli",
		"macos":    "macos-terminal",
		"bsd":      "bsd-terminal",
		"freedos":  "freedos",
		"source":   "source",
		"appimage": "appimage",
	}

	// Platform release packages (via release-package-platform.sh)
	platformPkgMap := map[string]string{
		"freebsd": "freebsd",
		"openbsd": "openbsd",
		"netbsd":  "netbsd",
		"illumos": "illumos",
		"arm64":   "linux-arm64",
	}

	if args[0] == "all" {
		for _, p := range []string{"linux", "windows", "macos", "bsd", "freedos"} {
			if code := buildRelease(repoRoot, platformMap[p]); code != 0 {
				return code
			}
		}
		return 0
	}

	for _, arg := range args {
		if arg[0] == '-' {
			continue
		}
		if code := releasePlatform(repoRoot, arg, platformMap, platformPkgMap); code != 0 {
			return code
		}
	}
	return 0
}

// releasePlatform packages one named platform by the table that knows it.
func releasePlatform(repoRoot, name string, scripted, tooled map[string]string) int {
	if pkgArg, ok := scripted[name]; ok {
		return buildRelease(repoRoot, pkgArg)
	}
	if pkgArg, ok := tooled[name]; ok {
		return buildPlatformRelease(repoRoot, pkgArg)
	}
	fmt.Fprintf(os.Stderr, "Unknown release platform: %s\n", name)
	return 2
}

func buildRelease(repoRoot, pkgArg string) int {
	log.Info(tag, fmt.Sprintf("Building release: %s", pkgArg))
	script := filepath.Join(repoRoot, "scripts", "release-package.sh")
	cmd := exec.Command("bash", script, pkgArg)
	cmd.Dir = repoRoot
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr
	if err := cmd.Run(); err != nil {
		log.Fail(tag, fmt.Sprintf("Release %s failed: %v", pkgArg, err))
		return 1
	}
	log.OK(tag, fmt.Sprintf("Release %s complete.", pkgArg))
	return 0
}

func buildPlatformRelease(repoRoot, platform string) int {
	log.Info(tag, fmt.Sprintf("Building platform release: %s", platform))

	releaseBin := filepath.Join(repoRoot, "build", "tools", "release")
	if _, err := os.Stat(releaseBin); os.IsNotExist(err) {
		log.Info(tag, "Building release tool...")
		buildCmd := exec.Command("go", "build", "-trimpath", "-ldflags=-s -w", "-o", releaseBin, "./cmd/release/")
		buildCmd.Dir = filepath.Join(repoRoot, "tools")
		buildCmd.Env = append(os.Environ(),
			"GOMODCACHE="+filepath.Join(repoRoot, "build", "go", "mod"),
			"GOCACHE="+filepath.Join(repoRoot, "build", "go", "cache"))
		if out, err := buildCmd.CombinedOutput(); err != nil {
			log.Fail(tag, fmt.Sprintf("Failed to build release tool: %v\n%s", err, out))
			return 1
		}
	}

	cmd := exec.Command(releaseBin, platform)
	cmd.Dir = repoRoot
	cmd.Env = append(os.Environ(), "UMBRAVOX_ROOT="+repoRoot)
	cmd.Stdout = os.Stdout
	cmd.Stderr = os.Stderr
	if err := cmd.Run(); err != nil {
		if exitErr, ok := err.(*exec.ExitError); ok {
			return exitErr.ExitCode()
		}
		log.Fail(tag, fmt.Sprintf("Platform release %s failed: %v", platform, err))
		return 1
	}
	log.OK(tag, fmt.Sprintf("Platform release %s complete.", platform))
	return 0
}

func releaseSmoke(repoRoot, platform string) int {
	log.Info(tag, fmt.Sprintf("Running release smoke test: %s", platform))
	// Delegate to the Go implementation (./uv vm smoke release qemu).
	// Set UMBRAVOX_QEMU_PROFILE so the pinned-boot profile helper resolves
	// correctly, then call vmSmokeRelease directly — no shell required.
	if err := os.Setenv("UMBRAVOX_QEMU_PROFILE", platform); err != nil {
		log.Fail(tag, fmt.Sprintf("Failed to set UMBRAVOX_QEMU_PROFILE: %v", err))
		return 1
	}
	return vmSmokeRelease([]string{"qemu"})
}

func releaseCompliance(repoRoot string) int {
	log.Info(tag, "Running compliance checks (SBOM, license, checksums)...")
	cmd := `cabal run umbravox -- release-sbom-generate && \
cabal run umbravox -- release-license-check && \
cabal run umbravox -- release-checksums 2>&1`
	return execInVM(cmd, qemu.ProfileDev, 15*time.Minute)
}
