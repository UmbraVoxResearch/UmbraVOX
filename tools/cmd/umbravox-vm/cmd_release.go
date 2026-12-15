// SPDX-License-Identifier: Apache-2.0
package main

import (
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/qemu"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// runRelease handles: uv release [PLATFORM...] [--smoke TARGET] [--compliance]
func runRelease(args []string) int {
	if len(args) == 0 {
		fmt.Println("BLOCKED: candidate application release packaging not implemented")
		fmt.Println("Legacy diagnostic flags only:")
		fmt.Println("Platforms: linux, windows, macos, bsd, freedos, source,")
		fmt.Println("           freebsd, openbsd, netbsd, illumos, arm64, appimage, all")
		fmt.Println("Flags:     --smoke <platform>  Run release smoke test")
		fmt.Println("           --compliance         SBOM/license/checksums")
		return 0
	}

	// The secure-mvp release command is intentionally fail-closed: it can
	// only ever exit non-zero until every required gate exists and passes
	// for the exact candidate digest.  It is never a skip or a warning.
	if args[0] == "secure-mvp" {
		log.Fail(tag, "BLOCKED: secure-mvp release gate is not satisfiable")
		fmt.Println("Required before a production MVP candidate can be released:")
		fmt.Println("  1. D06-C: AES-256-GCM, SHA-256, VRF and scrypt complete")
		fmt.Println("     the five-stage extraction chain (F* pure spec, Low* equivalence/CT,")
		fmt.Println("     KaRaMeL extraction, CryptoGen FFI, independent expert review); the")
		fmt.Println("     other primitives run portable HACL* only (ML-KEM-768: portable")
		fmt.Println("     mlkem-native, T13), each with an independent oracle suite and")
		fmt.Println("     its ledger entries (T10, T13).")
		fmt.Println("  2. ./uv test secure-mvp passes for the exact candidate digest.")
		fmt.Println("  3. ./uv check passes (lint, format, license, complexity,")
		fmt.Println("     generated headers/drift, assurance, pre-release).")
		fmt.Println("  4. AT-01..AT-16 adversarial integration evidence exists with no skips.")
		fmt.Println("  5. Two independent clean builds and a signed manifest/SBOM/NOTICE.")
		fmt.Println("  6. Independent review closure and owner exact-digest acceptance (AT-12).")
		return 1
	}

	if args[0] != "--smoke" && args[0] != "--compliance" {
		log.Fail(tag, "BLOCKED: application release packaging requires candidate-bound security and assurance gates")
		return 1
	}
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	// Handle flags
	for i := 0; i < len(args); i++ {
		if args[i] == "--smoke" && len(args) == 2 && i == 0 {
			return releaseSmoke(repoRoot, args[i+1])
		}
		if args[i] == "--compliance" && len(args) == 1 {
			return releaseCompliance(repoRoot)
		}
	}

	return 2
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
		if pkgArg, ok := platformMap[arg]; ok {
			if code := buildRelease(repoRoot, pkgArg); code != 0 {
				return code
			}
		} else if pkgArg, ok := platformPkgMap[arg]; ok {
			if code := buildPlatformRelease(repoRoot, pkgArg); code != 0 {
				return code
			}
		} else {
			fmt.Fprintf(os.Stderr, "Unknown release platform: %s\n", arg)
			return 2
		}
	}
	return 0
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
