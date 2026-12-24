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
	TUI      string // unix socket of the client's console (hvc0)
	LinkSock string // unix socket of the client's link (clients only)
	Capture  string // pcap file of the client's link, written by QEMU (empty: none)
	Reboots  bool   // the guest may reboot (PowerCut); otherwise QEMU exits on a reboot
}

// Resources of one VM.
type Resources struct {
	MemoryMB int
	Cores    int
}

func common(f VMFiles, r Resources) []string {
	args := []string{
		"-machine", "q35,accel=kvm",
		"-cpu", "host",
		"-m", strconv.Itoa(r.MemoryMB),
		"-smp", strconv.Itoa(r.Cores),
		"-nodefaults", "-display", "none", "-vga", "none",
		"-drive", "if=virtio,format=qcow2,file=" + f.Overlay,
		"-drive", "if=virtio,format=raw,readonly=on,file=" + f.Config,
		"-virtfs", fmt.Sprintf("local,path=%s,mount_tag=output,security_model=mapped-xattr,id=output", f.Output),
		"-serial", "file:" + f.Console,
	}
	if !f.Reboots {
		args = append(args, "-no-reboot")
	}
	return args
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
// and its virtio console (hvc0) on a listening unix socket for the harness.
func ClientArgs(i int, f VMFiles, r Resources) []string {
	args := common(f, r)
	args = append(args,
		"-drive", "if=virtio,format=raw,readonly=on,file="+f.App,
		"-netdev", fmt.Sprintf("stream,id=l0,server=off,reconnect-ms=500,addr.type=unix,addr.path=%s", f.LinkSock),
		"-device", fmt.Sprintf("virtio-net-pci,netdev=l0,mac=%s", MAC(i, false)),
		// wait=on: QEMU holds the guest until the harness is connected,
		// so nothing the client writes to its console (its first prompt is
		// printed within a second of the role script starting it) is
		// dropped. The harness dials every client's terminal right
		// after starting its VM (tnRun.start).
		// The client's terminal is a virtio console (/dev/hvc0 in the
		// guest), not the ISA 16550 of ttyS1: the client redraws its
		// whole screen (about 10 KB) for every key, and the emulated
		// UART moved it one byte per exit at about 9.5 KB/s (measured
		// 2026-12-19: a 24-character fingerprint took half a minute),
		// where the virtqueue carries a redraw in a few writes.
		"-chardev", fmt.Sprintf("socket,id=tui,path=%s,server=on,wait=on", f.TUI),
		"-device", "virtio-serial-pci,id=vser",
		"-device", "virtconsole,chardev=tui,name=umbravox-tui",
	)
	if f.Capture != "" {
		// Every frame of this client's link, both directions, as QEMU
		// sees it: the capture needs no tool in the guest image.
		args = append(args, "-object", "filter-dump,id=cap0,netdev=l0,file="+f.Capture)
	}
	return args
}

// LinkSocket is the socket of a client's link. Unix socket paths are limited
// to 107 bytes; the caller keeps sockDir short.
func LinkSocket(sockDir, client string) string {
	return filepath.Join(sockDir, client+".link")
}
