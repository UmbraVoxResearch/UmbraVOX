// SPDX-License-Identifier: Apache-2.0

package testnet

import (
	"os/exec"
	"slices"
	"strings"
	"testing"
	"time"
)

func TestPowerCutScript(t *testing.T) {
	s := PowerCutScript("echo x > /tmp/y")
	if out, err := exec.Command("bash", "-n", "-c", s).CombinedOutput(); err != nil {
		t.Fatalf("bash -n: %v %s", err, out)
	}
	done, cut := strings.Index(s, ".done"), strings.Index(s, "sysrq-trigger")
	if done < 0 || cut < done || strings.Contains(s, "sync") {
		t.Errorf("script %q", s)
	}
}

func TestBootsMatch(t *testing.T) {
	if bootsMatch([]string{"a", "b"}, 2) != nil {
		t.Error("two boots")
	}
	for _, bad := range [][]string{{"a"}, {"a", "b", "c"}, {"a", "a"}} {
		if bootsMatch(bad, 2) == nil {
			t.Errorf("accepted %v", bad)
		}
	}
}

// QEMU exits on a reboot unless the VM is one that is power cut.
func TestNoRebootUnlessAsked(t *testing.T) {
	r := Resources{MemoryMB: 1, Cores: 1}
	if !slices.Contains(ClientArgs(0, VMFiles{}, r), "-no-reboot") ||
		slices.Contains(ClientArgs(0, VMFiles{Reboots: true}, r), "-no-reboot") {
		t.Error("-no-reboot")
	}
	vm := &VM{Name: "a1"}
	if _, err := vm.PowerCut("true", func() {}, time.Second); err == nil {
		t.Error("a VM with no reboot was cut")
	}
}

// Only a client with DiskData gets the data directory on the disk.
func TestDataDisk(t *testing.T) {
	if dataDisk(false) != "" || !strings.Contains(dataDisk(true), "mount --bind /var/lib/uat-data /work/data") {
		t.Error("dataDisk")
	}
	if out, err := exec.Command("bash", "-n", "-c", dataDisk(true)).CombinedOutput(); err != nil {
		t.Errorf("bash -n: %v %s", err, out)
	}
}
