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
	// The second link of a client with one (Client.Second), and its pcap.
	LinkSock2, Capture2 string
	Reboots             bool // the guest may reboot (PowerCut); otherwise QEMU exits on a reboot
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
		args = append(args, networkPort("l"+strconv.Itoa(i), LinkSocket(sockDir, c.Name), MAC(i, true))...)
		if c.Second != "" {
			args = append(args, networkPort("s"+strconv.Itoa(i), LinkSocket(sockDir, c.Name+"-b"), MAC(secondNIC(i), true))...)
		}
	}
	return args
}

// networkPort is one listening NIC of the network VM.
func networkPort(id, sock, mac string) []string {
	return []string{
		"-netdev", fmt.Sprintf("stream,id=%s,server=on,addr.type=unix,addr.path=%s", id, sock),
		"-device", fmt.Sprintf("virtio-net-pci,netdev=%s,mac=%s", id, mac),
	}
}

// clientLink is one NIC of a client, with its capture when capture is set.
// Every frame of the link, both directions, is captured as QEMU sees it: the
// capture needs no tool in the guest image.
func clientLink(id, sock, mac, capture string) []string {
	args := []string{
		"-netdev", fmt.Sprintf("stream,id=%s,server=off,reconnect-ms=500,addr.type=unix,addr.path=%s", id, sock),
		"-device", fmt.Sprintf("virtio-net-pci,netdev=%s,mac=%s", id, mac),
	}
	if capture != "" {
		args = append(args, "-object", fmt.Sprintf("filter-dump,id=cap-%s,netdev=%s,file=%s", id, id, capture))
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
	args = append(args, clientLink("l0", f.LinkSock, MAC(i, false), f.Capture)...)
	if f.LinkSock2 != "" {
		args = append(args, clientLink("l1", f.LinkSock2, MAC(secondNIC(i), false), f.Capture2)...)
	}
	return args
}

// LinkSocket is the socket of a client's link. Unix socket paths are limited
// to 107 bytes; the caller keeps sockDir short.
func LinkSocket(sockDir, client string) string {
	return filepath.Join(sockDir, client+".link")
}
