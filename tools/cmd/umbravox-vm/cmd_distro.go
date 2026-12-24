// SPDX-License-Identifier: Apache-2.0
package main

// ./uv vm distro: the verified dist/ package on an unmodified Debian cloud
// image (tools/pkg/distro; REV-11). Root logs in on the serial console and
// runs the script of the package disk; the package runs as an ordinary user
// with its terminal on a virtio console, read with the test network's
// terminal. The result file records what was tested; any step that did not
// run or did not pass fails the command.

import (
	"context"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/disk"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/dist"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/distro"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/log"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
	"github.com/UmbraVoxResearch/vmctl"
)

const (
	distroHome = "/home/umb"
	distroRun  = "bash /mnt/pkg/" + distro.GuestScript + " "
)

// distroResult is build/vm-output/distro/result.json.
type distroResult struct {
	Passed  bool               `json:"passed"`
	Image   string             `json:"image"`
	ImageID string             `json:"image_sha512"`
	CPU     string             `json:"qemu_cpu"`
	Package dist.InstallRecord `json:"package"`
	Guest   map[string]string  `json:"guest"`
	Mapped  []string           `json:"mapped_files"`
	Wrote   []string           `json:"written_files"`
	Steps   []string           `json:"steps"`
	Failure string             `json:"failure,omitempty"`
}

type distroCheck struct {
	out        string
	res        distroResult
	login, tui *testnet.Term
}

func vmDistro(args []string) int {
	if len(args) != 0 {
		fmt.Fprintln(os.Stderr, "Usage: ./uv vm distro")
		return 2
	}
	root, err := repo.Root()
	if err != nil {
		log.Fail(tag, err.Error())
		return 1
	}
	c := &distroCheck{out: filepath.Join(root, "build", "vm-output", "distro")}
	c.res = distroResult{Image: distro.ImageURL, ImageID: distro.ImageSHA, CPU: distro.CPU, Guest: map[string]string{}}
	// No result of an earlier run survives the start of this one.
	err = errors.Join(os.RemoveAll(c.out), os.MkdirAll(c.out, 0o755))
	if err == nil {
		err = c.run(root)
	}
	return c.finish(err)
}

func (c *distroCheck) finish(err error) int {
	c.res.Passed = err == nil
	if err != nil {
		c.res.Failure = err.Error()
	}
	data, merr := json.MarshalIndent(c.res, "", "  ")
	path := filepath.Join(c.out, "result.json")
	if merr == nil {
		merr = os.WriteFile(path, append(data, '\n'), 0o644)
	}
	if err := errors.Join(err, merr); err != nil {
		log.Fail(tag, "distro check: "+err.Error()+" ("+path+")")
		return 1
	}
	log.Info(tag, "distro check passed: "+path)
	return 0
}

func (c *distroCheck) step(name string, err error) error {
	if err != nil {
		return fmt.Errorf("%s: %w", name, err)
	}
	c.res.Steps = append(c.res.Steps, name)
	log.Info(tag, "passed: "+name)
	return nil
}

// disks verifies dist/ and the image and makes the two disks of the run.
func (c *distroCheck) disks(root, tmp string) (overlay, pkgDisk string, err error) {
	pkg, err := dist.OpenVerified(root, dist.InstallTarget)
	if err != nil {
		return "", "", fmt.Errorf("no verified package (./uv build, ./uv check dist): %w", err)
	}
	image, err := distro.Fetch(filepath.Join(root, "build", "vm", "distro"))
	if err != nil {
		return "", "", err
	}
	stage := filepath.Join(tmp, "stage")
	if c.res.Package, err = pkg.Stage(stage); err != nil {
		return "", "", err
	}
	if err := os.WriteFile(filepath.Join(stage, distro.GuestScript), distro.Script, 0o644); err != nil {
		return "", "", err
	}
	pkgDisk = filepath.Join(tmp, "pkg.ext2")
	if err := (&vmctl.DiskManager{}).CreateAppDisk(stage, pkgDisk); err != nil {
		return "", "", err
	}
	ov, err := disk.CreateOverlay(image, tmp)
	if err != nil {
		return "", "", err
	}
	return ov.Path, pkgDisk, nil
}

func (c *distroCheck) run(root string) error {
	vmTmp := filepath.Join(root, "build", "vm", "tmp")
	if err := prepareTmpDir(vmTmp); err != nil {
		return err
	}
	tmp := filepath.Join(vmTmp, "dr")
	if err := os.MkdirAll(tmp, 0o755); err != nil {
		return err
	}
	defer os.RemoveAll(tmp)
	overlay, pkgDisk, err := c.disks(root, tmp)
	if err != nil {
		return err
	}
	ctx, cancel := context.WithTimeout(context.Background(), 20*time.Minute)
	defer cancel()
	login, tui := filepath.Join(tmp, "login"), filepath.Join(tmp, "tui")
	vm, err := testnet.StartVM(ctx, "distro", testnet.VMFiles{Output: c.out},
		distro.QEMUArgs(overlay, pkgDisk, login, tui))
	if err != nil {
		return err
	}
	defer vm.Stop(5 * time.Second)
	// QEMU waits for each console in turn before the guest boots.
	if c.login, err = testnet.DialTerm(login, 40, 200, time.Minute); err != nil {
		return err
	}
	if c.tui, err = testnet.DialTerm(tui, tnRows, tnCols, time.Minute); err != nil {
		return err
	}
	defer c.dump()
	return c.guest()
}

// dump keeps both consoles as evidence.
func (c *distroCheck) dump() {
	for name, t := range map[string]*testnet.Term{"login": c.login, "client": c.tui} {
		_ = os.WriteFile(filepath.Join(c.out, name+".raw"), []byte(t.Screen.Raw()), 0o644)
	}
}

var distroRC = regexp.MustCompile(`DRRC=(\d+)`)

// sh runs a command in the root shell and returns what it printed; another
// status than 0 is an error.
func (c *distroCheck) sh(cmd string, timeout time.Duration) (string, error) {
	mark := c.login.Screen.RawLen()
	if err := c.login.Send(cmd + "; echo DRRC=$?\r"); err != nil {
		return "", err
	}
	err := c.login.WaitFor("the end of a command", timeout,
		func(string) bool { return distroRC.MatchString(c.login.Screen.RawSince(mark)) })
	out := c.login.Screen.RawSince(mark)
	if err != nil {
		return out, err
	}
	if rc := distroRC.FindStringSubmatch(out)[1]; rc != "0" {
		return out, fmt.Errorf("status %s: %s", rc, testnet.LastLines(out, 6))
	}
	return out, nil
}

// phase runs one phase of the guest script and returns its facts.
func (c *distroCheck) phase(args string) (map[string][]string, error) {
	out, err := c.sh(distroRun+args, 5*time.Minute)
	return distro.Facts(out), err
}

// boot logs in as root and mounts the package disk.
func (c *distroCheck) boot() error {
	if err := c.login.WaitText("login:", 5*time.Minute); err != nil {
		return err
	}
	if err := c.login.Send("root\r"); err != nil {
		return err
	}
	if err := c.login.WaitText(":~#", time.Minute); err != nil {
		return err
	}
	_, err := c.sh("dmesg -n 1; mkdir -p /mnt/pkg && mount -o ro /dev/vdb /mnt/pkg", time.Minute)
	return err
}

func (c *distroCheck) prepare() error {
	p := c.res.Package
	facts, err := c.phase("prepare " + strings.Join([]string{
		testnet.ShellQuote(p.Artifact), testnet.ShellQuote(p.SHA256), testnet.ShellQuote(p.RootDir)}, " "))
	for k, v := range facts {
		c.res.Guest[k] = strings.Join(v, "; ")
	}
	if err != nil {
		return err
	}
	if c.res.Guest["version"] != p.VersionLine {
		return fmt.Errorf("--version says %q, the manifest %q", c.res.Guest["version"], p.VersionLine)
	}
	return nil
}

func (c *distroCheck) start() error {
	c.tui.Screen.Reset()
	_, err := c.phase("start")
	return err
}

func (c *distroCheck) quit() error {
	if err := c.tui.Type(testnet.KeyCtrlQ); err != nil {
		return err
	}
	facts, err := c.phase("exit-status")
	if err != nil {
		return err
	}
	if got := strings.Join(facts["exit"], ""); got != "0" {
		return fmt.Errorf("the client ended with status %q", got)
	}
	return nil
}

func (c *distroCheck) firstStart() error {
	if err := c.start(); err != nil {
		return err
	}
	if err := c.tui.StartupNamed("Debian", tnPass, 3*time.Minute); err != nil {
		return err
	}
	facts, err := c.phase("maps")
	if err != nil {
		return err
	}
	c.res.Mapped = facts["map"]
	return distro.CheckMaps(c.res.Mapped, distroHome+"/"+c.res.Package.RootDir)
}

func (c *distroCheck) secondStart() error {
	if err := c.start(); err != nil {
		return err
	}
	mark := c.tui.Screen.RawLen()
	if err := c.tui.Startup(tnPass, 3*time.Minute); err != nil {
		return err
	}
	if strings.Contains(c.tui.Screen.RawSince(mark), testnet.NamePromptText) {
		return errors.New("the second start asked for a name: the identity was not found")
	}
	return c.quit()
}

func (c *distroCheck) written() error {
	facts, err := c.phase("written")
	if err != nil {
		return err
	}
	c.res.Wrote = facts["wrote"]
	return distro.CheckWritten(c.res.Wrote, distroHome)
}

func (c *distroCheck) guest() error {
	for _, s := range []struct {
		name string
		run  func() error
	}{
		{"boot and log in", c.boot},
		{"no network, no /nix, SSE4.2 without AES or AVX; digest, unpack, --version, --help", c.prepare},
		{"first start: name, passphrase, main screen; only package files mapped", c.firstStart},
		{"quit", c.quit},
		{"second start unlocks, then quits", c.secondStart},
		{"only the data folder written", c.written},
	} {
		if err := c.step(s.name, s.run()); err != nil {
			return err
		}
	}
	return nil
}
