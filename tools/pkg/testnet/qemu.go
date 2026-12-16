// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"fmt"
	"path/filepath"
	"strconv"
)

// VMFiles are the host paths of one VM of a run.
type VMFiles struct {
	Overlay  string // qcow2 overlay of the test-network image
	Config   string // ext2 configuration disk (role.sh, name)
	App      string // ext2 application disk (clients only)
	Output   string // directory shared as 9p tag "output"
	Console  string // ttyS0 log file
	TUI      string // unix socket of ttyS1 (clients only)
	LinkSock string // unix socket of the client's link (clients only)
}

// Resources of one VM.
type Resources struct {
	MemoryMB int
	Cores    int
}

func common(f VMFiles, r Resources) []string {
	return []string{
		"-machine", "q35,accel=kvm",
		"-cpu", "host",
		"-m", strconv.Itoa(r.MemoryMB),
		"-smp", strconv.Itoa(r.Cores),
		"-nodefaults", "-display", "none", "-vga", "none",
		"-no-reboot",
		"-drive", "if=virtio,format=qcow2,file=" + f.Overlay,
		"-drive", "if=virtio,format=raw,readonly=on,file=" + f.Config,
		"-virtfs", fmt.Sprintf("local,path=%s,mount_tag=output,security_model=mapped-xattr,id=output", f.Output),
		"-serial", "file:" + f.Console,
	}
}

// NetworkArgs returns the QEMU arguments of the network VM: one NIC per
// client, each listening on that client's link socket (a QEMU stream netdev;
// no TAP device, no host network).
func NetworkArgs(t Topology, f VMFiles, r Resources, sockDir string) []string {
	args := common(f, r)
	for i, c := range t.Clients {
		id := "l" + strconv.Itoa(i)
		args = append(args,
			"-netdev", fmt.Sprintf("stream,id=%s,server=on,addr.type=unix,addr.path=%s", id, LinkSocket(sockDir, c.Name)),
			"-device", fmt.Sprintf("virtio-net-pci,netdev=%s,mac=%s", id, MAC(i, true)))
	}
	return args
}

// ClientArgs returns the QEMU arguments of client i: the application disk,
// its link socket (connecting to the network VM, retried until it listens)
// and ttyS1 on a listening unix socket for the harness.
func ClientArgs(i int, f VMFiles, r Resources) []string {
	args := common(f, r)
	args = append(args,
		"-drive", "if=virtio,format=raw,readonly=on,file="+f.App,
		"-netdev", fmt.Sprintf("stream,id=l0,server=off,reconnect-ms=500,addr.type=unix,addr.path=%s", f.LinkSock),
		"-device", fmt.Sprintf("virtio-net-pci,netdev=l0,mac=%s", MAC(i, false)),
		"-chardev", fmt.Sprintf("socket,id=tui,path=%s,server=on,wait=off", f.TUI),
		"-serial", "chardev:tui",
	)
	return args
}

// LinkSocket is the socket of a client's link. Unix socket paths are limited
// to 107 bytes; the caller keeps sockDir short.
func LinkSocket(sockDir, client string) string {
	return filepath.Join(sockDir, client+".link")
}
