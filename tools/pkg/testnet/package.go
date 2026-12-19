// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"errors"
	"fmt"
	"regexp"
)

// InstallDir is where a client VM unpacks the package it installs
// (the package disk's archive, verified against the build's SHA256SUMS;
// packaging/linux-x86_64/INSTALL.txt, "Install").
const InstallDir = "/opt/umbravox"

// Package is the distributable a client VM installs: the one the harness
// verified in dist/ (tools/pkg/dist.OpenVerified) and staged on the
// package disk. The client role checks the archive's digest against
// SHA256SUMS and SHA256 before it unpacks it under InstallDir, and runs
// the installed launcher InstallDir/Root/bin/umbravox, never a built
// bundle of the checkout.
type Package struct {
	Target string // the archive's directory on the package disk and in dist/
	File   string // the archive's name (umbravox-<version>-linux-x86_64-strict.tar.gz)
	Root   string // the archive's single top-level directory (File without .tar.gz)
	SHA256 string // the archive's digest, as the manifest records it
}

var (
	safePackageFile = regexp.MustCompile(`^[A-Za-z0-9][A-Za-z0-9._-]*\.tar\.gz$`)
	safePackageID   = regexp.MustCompile(`^[a-z0-9][a-z0-9_-]{0,63}$`)
	safePackageHex  = regexp.MustCompile(`^[0-9a-f]{64}$`)
)

// Path is the archive's path on the package disk (mounted at /app).
func (p Package) Path() string { return "/app/" + p.Target + "/" + p.File }

// Installed is the installed package's directory in the client VM.
func (p Package) Installed() string { return InstallDir + "/" + p.Root }

// validate refuses a package the role script could not name safely: the
// names become shell words and paths in the guest.
func (p Package) validate() error {
	switch {
	case !safePackageID.MatchString(p.Target):
		return fmt.Errorf("package target %q", p.Target)
	case !safePackageFile.MatchString(p.File):
		return fmt.Errorf("package file %q", p.File)
	case p.Root != p.File[:len(p.File)-len(".tar.gz")]:
		return fmt.Errorf("package root %q is not the archive's name %q", p.Root, p.File)
	case !safePackageHex.MatchString(p.SHA256):
		return fmt.Errorf("package digest %q", p.SHA256)
	}
	return nil
}

// ErrNoPackage is what the role script refuses to build without: a
// client VM runs the installed dist/ package, never build/runtime.
var ErrNoPackage = errors.New("no package to install: the client role installs the verified dist/ package (tools/pkg/dist.OpenVerified)")
