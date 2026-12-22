// SPDX-License-Identifier: Apache-2.0
package disk

import (
	"fmt"
	"io/fs"
	"os"
	"os/exec"
	"path/filepath"

	"github.com/UmbraVoxResearch/vmctl"
)

// CreateSourceDisk exports the worktree at repoRoot into an ext2 disk image.
// initScript is written as .vm-init.sh. execCmd, if non-empty, is written as
// .vm-exec-cmd (read by the init script at boot). Returns the path to the
// disk image file; the caller must remove it when done.
func CreateSourceDisk(repoRoot, tmpDir, initScript, execCmd string) (string, error) {
	if err := os.MkdirAll(tmpDir, 0o755); err != nil { // #nosec G301 -- temp directory
		return "", fmt.Errorf("create temp dir: %w", err)
	}

	diskFile, err := os.CreateTemp(tmpDir, fmt.Sprintf("uv-source.%d.*.ext2", os.Getpid()))
	if err != nil {
		return "", fmt.Errorf("create source disk temp file: %w", err)
	}
	diskPath := diskFile.Name()
	diskFile.Close()
	os.Remove(diskPath) // genext2fs creates it

	srcDir, err := os.MkdirTemp(tmpDir, "uv-src.")
	if err != nil {
		return "", fmt.Errorf("create source temp dir: %w", err)
	}
	defer os.RemoveAll(srcDir)

	if err := exportWorktree(repoRoot, srcDir); err != nil {
		return "", err
	}
	if err := buildGuestInit(srcDir); err != nil {
		return "", err
	}
	if err := writeGuestFiles(srcDir, initScript, execCmd); err != nil {
		return "", err
	}

	// Calculate actual content size and add 50% headroom + 64 MB for inodes.
	// This avoids creating a fixed-size 1 GB image when disk space is tight.
	sizeBlocks := sourceDiskBlocks(srcDir)

	// Build ext2 image via vmctl
	dm := &vmctl.DiskManager{}
	if err := dm.CreateSourceDisk(srcDir, diskPath, sizeBlocks); err != nil {
		_ = os.Remove(diskPath)
		return "", err
	}

	return diskPath, nil
}

// exportWorktree copies the worktree to srcDir via tar, excluding
// large/generated dirs.
func exportWorktree(repoRoot, srcDir string) error {
	tarCreate := exec.Command("tar",
		"-C", repoRoot,
		"--exclude=.git",
		"--exclude=.umbravox-data",
		"--exclude=.claude",
		"--exclude=.codex",
		"--exclude=tools/bin/vm-init",
		"--exclude=.vm-source-ready",
		"--exclude=.vm-exec-cmd",
		"--exclude=.vm-init.sh",
		"--exclude=dist-newstyle",
		"--exclude=build",
		"--exclude=result",
		"-cf", "-", ".")
	return pipeCommands(tarCreate, exec.Command("tar", "-xf", "-", "-C", srcDir))
}

// pipeCommands runs tarCreate into tarExtract and waits for both.
func pipeCommands(tarCreate, tarExtract *exec.Cmd) error {
	pipe, err := tarCreate.StdoutPipe()
	if err != nil {
		return fmt.Errorf("tar pipe: %w", err)
	}
	tarExtract.Stdin = pipe

	if err := tarCreate.Start(); err != nil {
		return fmt.Errorf("tar create start: %w", err)
	}
	if err := tarExtract.Start(); err != nil {
		_ = tarCreate.Process.Kill()
		_ = tarCreate.Wait()
		return fmt.Errorf("tar extract start: %w", err)
	}
	extractErr := tarExtract.Wait()
	_ = pipe.Close()
	if extractErr != nil {
		_ = tarCreate.Process.Kill()
	}
	createErr := tarCreate.Wait()
	if createErr != nil {
		return fmt.Errorf("tar create: %w", createErr)
	}
	if extractErr != nil {
		return fmt.Errorf("tar extract: %w", extractErr)
	}
	return nil
}

// buildGuestInit cross-compiles the vm-init binary for the guest (static,
// linux/amd64).  A failed build must not fall back to stale guest code.
func buildGuestInit(srcDir string) error {
	binDir := filepath.Join(srcDir, "tools", "bin")
	if err := os.MkdirAll(binDir, 0o755); err != nil {
		return err
	}
	goBuild := exec.Command("go", "build", "-trimpath", "-ldflags=-s -w", "-o", filepath.Join(binDir, "vm-init"), "./cmd/vm-init")
	goBuild.Dir = filepath.Join(srcDir, "tools")
	goBuild.Env = append(os.Environ(), "CGO_ENABLED=0", "GOOS=linux", "GOARCH=amd64", "GOTOOLCHAIN=local", "GOPROXY=off", "GOSUMDB=off", "GOWORK=off", "GOFLAGS=")
	if out, err := goBuild.CombinedOutput(); err != nil {
		return fmt.Errorf("vm-init cross-compile failed: %w\n%s", err, out)
	}
	return nil
}

// writeGuestFiles writes the init script and, when there is one, the exec
// command file.
func writeGuestFiles(srcDir, initScript, execCmd string) error {
	if err := os.WriteFile(filepath.Join(srcDir, ".vm-init.sh"), []byte(initScript), 0o755); err != nil {
		return fmt.Errorf("write init script: %w", err)
	}
	if execCmd != "" {
		if err := os.WriteFile(filepath.Join(srcDir, ".vm-exec-cmd"), []byte(execCmd+"\n"), 0o644); err != nil {
			return fmt.Errorf("write exec command file: %w", err)
		}
	}
	return nil
}

// PlainFlakeTree makes an exported tree a plain Nix flake when its .git is a
// worktree pointer file rather than a repository. The file names the main
// checkout's .git/worktrees/<name>, a directory the guest does not have, and
// nix would refuse to open the flake as a Git tree there. Without .git nix
// copies the directory as a path flake: the same flake.lock, every file of
// the export. A real .git directory (the main checkout) is kept, so the
// builder's Git-tree semantics are unchanged there. It reports whether a
// pointer file was removed.
func PlainFlakeTree(srcDir string) (bool, error) {
	g := filepath.Join(srcDir, ".git")
	fi, err := os.Lstat(g)
	if os.IsNotExist(err) {
		return false, nil
	}
	if err != nil {
		return false, err
	}
	if fi.IsDir() {
		return false, nil
	}
	if err := os.Remove(g); err != nil {
		return false, fmt.Errorf("remove the worktree pointer %s: %w", g, err)
	}
	return true, nil
}

// sourceDiskBlocks calculates the ext2 block count (1 KB blocks) needed to
// hold srcDir.  It walks the directory, sums file sizes, and adds 50%
// headroom plus 64 MB for filesystem metadata and inodes.  The minimum
// returned is 65536 (64 MB) to satisfy genext2fs minimum requirements.
func sourceDiskBlocks(srcDir string) int {
	var totalBytes int64
	_ = filepath.WalkDir(srcDir, func(_ string, d fs.DirEntry, err error) error {
		if err != nil || d.IsDir() {
			return nil
		}
		if info, err := d.Info(); err == nil {
			totalBytes += info.Size()
		}
		return nil
	})
	// 1 KB blocks, 50% headroom, 64 MB metadata floor.
	blocks := int(totalBytes/1024*3/2) + 65536
	if blocks < 65536 {
		blocks = 65536
	}
	return blocks
}
