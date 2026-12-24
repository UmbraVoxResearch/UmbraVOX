// SPDX-License-Identifier: Apache-2.0

// Package distro is the check of the Linux package on an ordinary
// distribution (REV-11, "qualified distro/ISA"): an unmodified official
// Debian cloud image, without a network device, on a CPU with SSE4.2 and
// neither AES-NI nor AVX.
package distro

import (
	"crypto/sha512"
	_ "embed" // the guest script
	"encoding/hex"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"net/http"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"time"
)

// The pinned image: a dated build of cloud.debian.org (nocloud: root logs in
// on the serial console without a password; no cloud-init). The digest is
// the line of that build's SHA512SUMS; moving to another build changes both.
const (
	ImageName = "debian-13-nocloud-amd64-20261217-2695.qcow2"
	ImageURL  = "https://cloud.debian.org/images/cloud/trixie/20261217-2695/" + ImageName
	ImageSHA  = "614fad3eb62fa8863cff30e27dd5728e61a815f07d31e1c369da9afa00f5109c" +
		"e5cfbb156a62136872f488d6e1537be4939213af180664154528173596a4437a"
	// CPU has SSE4.2 and neither AES-NI nor AVX (the guest checks).
	CPU = "Nehalem"
)

// Script is what the guest runs (from the package disk, as GuestScript).
//
//go:embed guest.sh
var Script []byte

// GuestScript is the script's name on the package disk.
const GuestScript = "distro.sh"

func fileSHA512(path string) (string, error) {
	f, err := os.Open(path)
	if err != nil {
		return "", err
	}
	defer f.Close()
	h := sha512.New()
	if _, err := io.Copy(h, f); err != nil {
		return "", err
	}
	return hex.EncodeToString(h.Sum(nil)), nil
}

// verify refuses a file whose digest is not want.
func verify(path, want string) error {
	got, err := fileSHA512(path)
	if err != nil {
		return err
	}
	if got != want {
		return fmt.Errorf("%s: SHA-512 %s, pinned %s: refused (delete it to fetch again)", path, got, want)
	}
	return nil
}

// httpsClient follows redirects (cloud.debian.org sends to mirrors) over
// https only.
func httpsClient() *http.Client {
	return &http.Client{
		Timeout: 30 * time.Minute,
		CheckRedirect: func(r *http.Request, via []*http.Request) error {
			if r.URL.Scheme != "https" || len(via) > 5 {
				return fmt.Errorf("refused redirect to %s", r.URL)
			}
			return nil
		},
	}
}

// Fetch returns the image in dir, verified; it is downloaded once.
func Fetch(dir string) (string, error) {
	return fetch(httpsClient(), ImageURL, filepath.Join(dir, ImageName), ImageSHA)
}

func fetch(c *http.Client, url, dest, want string) (string, error) {
	if !strings.HasPrefix(url, "https://") {
		return "", errors.New("the image is fetched over https only")
	}
	if _, err := os.Stat(dest); !errors.Is(err, fs.ErrNotExist) {
		if err != nil {
			return "", err
		}
		return dest, verify(dest, want)
	}
	if err := os.MkdirAll(filepath.Dir(dest), 0o755); err != nil {
		return "", err
	}
	part := dest + ".part"
	defer os.Remove(part)
	if err := download(c, url, part); err != nil {
		return "", err
	}
	if err := verify(part, want); err != nil {
		return "", err
	}
	return dest, os.Rename(part, dest)
}

func download(c *http.Client, url, dest string) error {
	resp, err := c.Get(url)
	if err != nil {
		return err
	}
	defer resp.Body.Close()
	if resp.StatusCode != http.StatusOK {
		return fmt.Errorf("download %s: HTTP %d", url, resp.StatusCode)
	}
	f, err := os.Create(dest)
	if err != nil {
		return err
	}
	_, err = io.Copy(f, io.LimitReader(resp.Body, 4<<30))
	return errors.Join(err, f.Close())
}

// Overlay makes the run's own disk on top of the image, which stays as
// published. The image is qcow2; pkg/disk's overlays are on raw images.
func Overlay(image, path string) error {
	out, err := exec.Command("qemu-img", "create", "-q", "-f", "qcow2", "-b", image, "-F", "qcow2", path).CombinedOutput()
	if err != nil {
		return fmt.Errorf("overlay of %s: %w: %s", image, err, out)
	}
	return nil
}

// firstBoot answers the questions systemd-firstboot asks on the console at an
// image's first start; the image itself stays as published.
var firstBoot = []string{
	"firstboot.locale=C.UTF-8", "firstboot.keymap=us", "firstboot.timezone=UTC",
	"passwd.plaintext-password.root=", "passwd.shell.root=/bin/bash",
}

// QEMUArgs boots the overlay with the package disk read-only, the serial
// console on the socket login, the client's console on tui, and no network
// device. The image's GRUB stops without a display adapter, so there is one
// (shown nowhere).
func QEMUArgs(overlay, pkgDisk, login, tui string) []string {
	socket := func(id, path string) string { return "socket,id=" + id + ",path=" + path + ",server=on,wait=on" }
	args := []string{
		"-machine", "q35,accel=kvm", "-cpu", CPU, "-m", "1024", "-smp", "1",
		"-nodefaults", "-display", "none", "-vga", "std", "-nic", "none", "-no-reboot",
		"-drive", "if=virtio,format=qcow2,file=" + overlay,
		"-drive", "if=virtio,format=raw,readonly=on,file=" + pkgDisk,
		"-chardev", socket("login", login), "-serial", "chardev:login",
		"-chardev", socket("tui", tui),
		"-device", "virtio-serial-pci,id=vser", "-device", "virtconsole,chardev=tui,name=umbravox-tui",
	}
	for _, cred := range firstBoot {
		args = append(args, "-smbios", "type=11,value=io.systemd.credential:"+cred)
	}
	return args
}

// Facts are the "DR key value" lines of the guest's output, by key.
func Facts(out string) map[string][]string {
	m := map[string][]string{}
	for _, l := range strings.Split(out, "\n") {
		// The shell's terminal codes before a command's first line end in CR.
		l = strings.TrimRight(l, "\r")
		rest, ok := strings.CutPrefix(l[strings.LastIndexByte(l, '\r')+1:], "DR ")
		if !ok {
			continue
		}
		k, v, _ := strings.Cut(rest, " ")
		m[k] = append(m[k], v)
	}
	return m
}

// CheckMaps requires that every file the client has mapped lies in the
// package at root, and that the bundled loader and C library are among them.
func CheckMaps(paths []string, root string) error {
	var outside []string
	found := map[string]bool{}
	for _, p := range paths {
		if !strings.HasPrefix(p, root+"/") {
			outside = append(outside, p)
		}
		found[filepath.Base(p)] = true
	}
	if outside != nil {
		return fmt.Errorf("mapped from outside the package: %s", strings.Join(outside, ", "))
	}
	if !found["libc.so.6"] || !found["ld-linux-x86-64.so.2"] {
		return fmt.Errorf("the bundled loader and libc are not mapped: %d files", len(paths))
	}
	return nil
}

// CheckWritten requires that the client wrote its identity store and
// nothing outside its data folder (home itself changes when the folder is
// made).
func CheckWritten(paths []string, home string) error {
	data := home + "/.umbravox"
	var outside []string
	stored := false
	for _, p := range paths {
		if p != home && p != data && !strings.HasPrefix(p, data+"/") {
			outside = append(outside, p)
		}
		stored = stored || p == data+"/identity.store"
	}
	if outside != nil {
		return fmt.Errorf("written outside the data folder: %s", strings.Join(outside, ", "))
	}
	if !stored {
		return errors.New("no identity store among the written files")
	}
	return nil
}
