// SPDX-License-Identifier: Apache-2.0
package main

// ./uv vm testnet at-10: the installed-package AT-10 probe (the MVP-09
// register, "AT-10 strict installed profile"), on the package a1 installed
// from dist/ (the strict profile, the exact archive bytes) in a clean VM.
// The control scripts are tools/pkg/testnet/at10.go: the CLI surface, the
// headless node's refusals, core files forbidden, the node not dumpable
// (as nobody, with a control), the disk writes of a first launch (with a
// control), logging off, and the launcher through a link with LD_* set
// (REV-D4, with a control). Every check is a recorded step that runs
// through the control channel; a script that does not run, or fails, is a
// failed step, never a pass.

import (
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/testnet"
)

// tnAT10Client: the client is not started at boot and gets no
// configuration; the probes run the installed programs themselves, each
// with the data directory it audits.
func tnAT10Client(testnet.Client) testnet.ClientOptions {
	return testnet.ClientOptions{Rows: tnRows, Cols: tnCols, StartApp: false}
}

// tnAT10 runs the probe on a1: the installed package's directory, then the
// scripts in order (the node is started by the third and ends by itself
// after its timeout).
func tnAT10(r *tnRun) {
	a1 := r.clients["a1"]
	P := testnet.InstallDir + "/" + r.pkg.RootDir
	t := 2 * time.Minute
	r.expectCtl(a1, "the strict client refuses its tooling subcommands and unknown commands with exit 64 (--help and --version still run: the control)", testnet.AT10ToolingScript(P), 0, t)
	r.expectCtl(a1, "umbravox-headless refuses unknown options, an unknown scenario, --peers and bad numbers with exit 64; --help prints its usage", testnet.AT10HeadlessScript(P), 0, t)
	r.expectCtl(a1, "the strict headless node starts as nobody from the installed package", testnet.AT10StartScript(P), 0, t)
	r.expectCtl(a1, "the strict node has core files forbidden (soft and hard limit 0)", testnet.AT10LimitsScript(), 0, t)
	r.expectCtl(a1, "the strict node is not dumpable: /proc/<pid>/mem is root's and its environment is unreadable to the same user (a plain process of nobody is the control)", testnet.AT10DumpableScript(), 0, t)
	r.expectCtl(a1, "the node's first launch changed only DATA and DATA/identity.store on every filesystem of the VM but the kernel's pseudo-filesystems and the probe's own output share (/nix, the journal and the VM's session accounting excluded by name; a file the probe writes elsewhere is seen: the control)", testnet.AT10AuditScript(), 0, t)
	r.expectCtl(a1, "the node ended with status 0 and runtime logging stayed off (no DATA/umbravox.log)", testnet.AT10EndScript(), 0, 3*t)
	r.expectCtl(a1, "the installed launcher follows a symbolic link and gives the bundled loader no LD_* variable (the direct loader run honours LD_DEBUG: the control)", testnet.AT10LauncherScript(P), 0, t)
}
