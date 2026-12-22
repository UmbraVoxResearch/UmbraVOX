// SPDX-License-Identifier: Apache-2.0
package main

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/ninep"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
	"github.com/UmbraVoxResearch/vmctl"
)

// vmKyber handles: ./uv vm kyber <subcommand>
func vmKyber(args []string) int {
	if len(args) == 0 || args[0] == "help" {
		fmt.Print(`Usage: ./uv vm kyber <subcommand>

Subcommands:
  generate-kat    Boot the Kyber768 oracle VM and write KAT vectors to
                  test/vectors/nist/mlkem768-kat.json and
                  build/differential/traces/kyber-kat.json.

The VM image is not built by this command (the host nix store is never touched):
a cached build/vm-images/kyber-oracle.raw of contrib/oracles/vm-kyber-oracle.nix is used, else it refuses.
The oracle generates 5 KAT vectors.
`)
		return 0
	}

	switch args[0] {
	case "generate-kat":
		return vmKyberGenerateKAT()
	default:
		fmt.Fprintf(os.Stderr, "Unknown kyber subcommand: %s\n", args[0])
		fmt.Fprintln(os.Stderr, "Run './uv vm kyber help' for usage.")
		return 2
	}
}

// vmKyberGenerateKAT boots the Kyber768 oracle VM, extracts the KAT JSON,
// copies it to the canonical locations, and updates SHA256SUMS.
func vmKyberGenerateKAT() int {
	repoRoot, err := repo.Root()
	if err != nil {
		log.Fail(tag, fmt.Sprintf("cannot find repo root: %v", err))
		return 1
	}

	// ── Build oracle image ────────────────────────────────────────────
	vmCacheDir := filepath.Join(repoRoot, "build", "vm-images")
	if err := os.MkdirAll(vmCacheDir, 0o755); err != nil {
		log.Fail(tag, fmt.Sprintf("cannot create vm-images dir: %v", err))
		return 1
	}
	oracleImg := filepath.Join(vmCacheDir, "kyber-oracle.raw")
	if !cachedKyberOracle(oracleImg) {
		return 1
	}

	// ── Prepare tmp + output directories ─────────────────────────────
	tmpDir := filepath.Join(repoRoot, "build", "vm-tmp", "kyber-oracle")
	if err := os.MkdirAll(tmpDir, 0o755); err != nil {
		log.Fail(tag, fmt.Sprintf("cannot create tmp dir: %v", err))
		return 1
	}
	defer os.RemoveAll(tmpDir)

	outputDir := filepath.Join(tmpDir, "output")
	if err := os.MkdirAll(outputDir, 0o700); err != nil {
		log.Fail(tag, fmt.Sprintf("cannot create output dir: %v", err))
		return 1
	}

	if err := bootKyberOracle(oracleImg, tmpDir, outputDir); err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	katSrc := filepath.Join(outputDir, "kyber-kat.json")
	vectorsDst, tracesDst, err := publishKAT(repoRoot, katSrc)
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}

	log.OK(tag, "Kyber768 KAT vectors generated successfully.")
	log.Info(tag, fmt.Sprintf("  Vectors: %s", vectorsDst))
	log.Info(tag, fmt.Sprintf("  Traces:  %s", tracesDst))
	log.Info(tag, "Run './uv test differential-kyber' to replay the traces.")
	return 0
}

// cachedKyberOracle reports whether the oracle image is there.  It is not
// built here: that would run nix on the host.
func cachedKyberOracle(oracleImg string) bool {
	if _, err := os.Stat(oracleImg); err == nil {
		log.Info(tag, fmt.Sprintf("Using cached oracle image: %s", oracleImg))
		return true
	}
	log.Fail(tag, "No Kyber768 oracle image, and it is not built on the host: the host nix store is never touched (AGENTS.md).")
	log.Info(tag, "The builder VM has no target for it yet. Build contrib/oracles/vm-kyber-oracle.nix inside the builder VM")
	log.Info(tag, fmt.Sprintf("and put its nixos.raw at %s.", oracleImg))
	return false
}

// bootKyberOracle runs the oracle VM, which must write kyber-kat.json into
// outputDir.
func bootKyberOracle(oracleImg, tmpDir, outputDir string) error {
	outputShare := ninep.DefaultOutputShare(outputDir)
	spec := &vmctl.VMSpec{
		Hypervisor: vmctl.HypervisorQEMU,
		BaseImage: vmctl.ImageRef{
			Path:   oracleImg,
			Format: vmctl.DiskFormatRaw,
		},
		Shares: []vmctl.ShareSpec{{
			HostPath:      outputShare.LocalPath,
			MountTag:      outputShare.MountTag,
			SecurityModel: string(outputShare.SecurityModel),
			ID:            outputShare.ID,
		}},
		Network:   vmctl.NetworkSpec{RawArgs: "-nic none"},
		Resources: vmctl.Resources{Fraction: 50, MinCores: 1, MinMemMB: 512},
		Timeout:   10 * time.Minute,
		NoReboot:  true,
	}

	log.Info(tag, "Booting Kyber768 oracle VM...")
	ctx, cancel := context.WithTimeout(context.Background(), spec.Timeout)
	defer cancel()

	result, bootErr := (&vmctl.QEMUHypervisor{}).Boot(ctx, spec, tmpDir)
	if bootErr != nil {
		return fmt.Errorf("QEMU boot error: %v", bootErr)
	}
	if result.ExitCode != 0 {
		return fmt.Errorf("Oracle VM exited with code %d", result.ExitCode)
	}
	if _, err := os.Stat(filepath.Join(outputDir, "kyber-kat.json")); os.IsNotExist(err) {
		return errors.New("Oracle VM did not produce kyber-kat.json in /output")
	}
	return nil
}

// publishKAT copies the oracle's vectors to their canonical locations,
// test/vectors/nist/mlkem768-kat.json and
// build/differential/traces/kyber-kat.json, and updates SHA256SUMS.
func publishKAT(repoRoot, katSrc string) (vectorsDst, tracesDst string, err error) {
	vectorsDir := filepath.Join(repoRoot, "test", "vectors", "nist")
	if err := os.MkdirAll(vectorsDir, 0o755); err != nil {
		return "", "", fmt.Errorf("cannot create vectors dir: %v", err)
	}
	vectorsDst = filepath.Join(vectorsDir, "mlkem768-kat.json")
	if err := copyFile(katSrc, vectorsDst); err != nil {
		return "", "", fmt.Errorf("cannot copy to vectors: %v", err)
	}

	tracesDir := filepath.Join(repoRoot, "build", "differential", "traces")
	if err := os.MkdirAll(tracesDir, 0o755); err != nil {
		return "", "", fmt.Errorf("cannot create traces dir: %v", err)
	}
	tracesDst = filepath.Join(tracesDir, "kyber-kat.json")
	if err := copyFile(katSrc, tracesDst); err != nil {
		return "", "", fmt.Errorf("cannot copy to traces: %v", err)
	}

	// ── Update SHA256SUMS ─────────────────────────────────────────────
	if err := updateSHA256Sums(repoRoot, vectorsDst, "nist/mlkem768-kat.json"); err != nil {
		return "", "", fmt.Errorf("cannot update SHA256SUMS: %v", err)
	}
	return vectorsDst, tracesDst, nil
}

// copyFile copies src to dst, creating or truncating dst.
func copyFile(src, dst string) error {
	in, err := os.Open(src)
	if err != nil {
		return fmt.Errorf("open src %s: %w", src, err)
	}
	defer in.Close()

	out, err := os.Create(dst)
	if err != nil {
		return fmt.Errorf("create dst %s: %w", dst, err)
	}
	defer out.Close()

	if _, err := io.Copy(out, in); err != nil {
		os.Remove(dst)
		return fmt.Errorf("copy: %w", err)
	}
	return nil
}

// updateSHA256Sums computes the SHA256 of filePath and upserts the entry for
// relName in test/vectors/SHA256SUMS.
func updateSHA256Sums(repoRoot, filePath, relName string) error {
	digest, err := sumsDigest(filePath)
	if err != nil {
		return err
	}

	sumsPath := filepath.Join(repoRoot, "test", "vectors", "SHA256SUMS")

	// Read existing content (tolerate missing file)
	var existing []byte
	if data, err := os.ReadFile(sumsPath); err == nil {
		existing = data
	}

	content := ""
	for _, l := range upsertSum(splitLines(string(existing)), relName, digest+"  "+relName) {
		content += l + "\n"
	}
	return os.WriteFile(sumsPath, []byte(content), 0o644)
}

func sumsDigest(filePath string) (string, error) {
	f, err := os.Open(filePath)
	if err != nil {
		return "", fmt.Errorf("open for hash: %w", err)
	}
	defer f.Close()
	h := sha256.New()
	if _, err := io.Copy(h, f); err != nil {
		return "", fmt.Errorf("hash: %w", err)
	}
	return hex.EncodeToString(h.Sum(nil)), nil
}

// upsertSum replaces the entries for relName (lines ending in it) with
// newEntry, appending it if there is none, and drops empty lines.
func upsertSum(lines []string, relName, newEntry string) []string {
	updated := make([]string, 0, len(lines)+1)
	replaced := false
	for _, line := range lines {
		if len(line) > len(relName) && line[len(line)-len(relName):] == relName {
			updated = append(updated, newEntry)
			replaced = true
		} else if line != "" {
			updated = append(updated, line)
		}
	}
	if !replaced {
		updated = append(updated, newEntry)
	}
	return updated
}
