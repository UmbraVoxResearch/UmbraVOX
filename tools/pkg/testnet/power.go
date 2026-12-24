// SPDX-License-Identifier: Apache-2.0

package testnet

// A power cut of a client VM: an immediate reboot without sync
// (sysrq b). The guest loses its page cache; what already reached the
// virtual disk survives, so this says nothing about a disk's own cache.
// Only a VM started with VMFiles.Reboots comes back; each boot adds its boot
// id to the output share, so a reboot nobody asked for is seen.

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"
)

const (
	bootsFile  = "boots.log"
	bootRecord = "cat /proc/sys/kernel/random/boot_id >> /output/" + bootsFile + "\n"
)

// PowerCutScript runs pre and reboots at once. It writes its own .done
// first (the output share is not cached): the control loop must not run it
// again after the boot. pre must not sync.
func PowerCutScript(pre string) string {
	return "set -e\n" + pre + "\necho 0 > \"${0%.sh}.done.tmp\"\nmv \"${0%.sh}.done.tmp\" \"${0%.sh}.done\"\necho b > /proc/sysrq-trigger\nsleep 60\nexit 1\n"
}

// boots are the boot ids the guest has recorded.
func (vm *VM) boots() []string {
	data, _ := os.ReadFile(filepath.Join(vm.Files.Output, bootsFile))
	return strings.Fields(string(data))
}

// BootsAsExpected fails unless the guest booted once plus once for each
// power cut, each boot with its own id.
func (vm *VM) BootsAsExpected() error {
	return bootsMatch(vm.boots(), vm.cuts+1)
}

func bootsMatch(ids []string, want int) error {
	seen := map[string]bool{}
	for _, id := range ids {
		seen[id] = true
	}
	if len(ids) != want || len(seen) != want {
		return fmt.Errorf("%d boots recorded (%d different), expected %d", len(ids), len(seen), want)
	}
	return nil
}

// PowerCut reboots the guest after the shell lines in pre and waits for it
// to be ready again. booting is called once the new boot has begun, before
// its application starts. It returns how long after the call the guest had
// run pre.
func (vm *VM) PowerCut(pre string, booting func(), timeout time.Duration) (time.Duration, error) {
	if err := vm.beforeCut(); err != nil {
		return 0, err
	}
	start := time.Now()
	rc, out, err := vm.Ctl(PowerCutScript(pre), 30*time.Second)
	took := time.Since(start)
	if err == nil && rc != 0 {
		err = fmt.Errorf("%s: exit %d before the cut: %s", vm.Name, rc, LastLines(out, 4))
	}
	if err != nil {
		return took, err
	}
	vm.cuts++
	if err := vm.awaitBoot(timeout); err != nil {
		return took, err
	}
	booting()
	return took, vm.WaitReady(timeout)
}

// beforeCut refuses a VM that cannot be cut and removes what the last boot
// left in the output share.
func (vm *VM) beforeCut() error {
	if !vm.Files.Reboots {
		return fmt.Errorf("%s: started with no reboot", vm.Name)
	}
	if err := vm.BootsAsExpected(); err != nil {
		return fmt.Errorf("%s before the cut: %w", vm.Name, err)
	}
	for _, f := range []string{"ready", "role-exit", "app-exit"} {
		if err := os.Remove(filepath.Join(vm.Files.Output, f)); err != nil && !os.IsNotExist(err) {
			return err
		}
	}
	return nil
}

func (vm *VM) awaitBoot(timeout time.Duration) error {
	deadline := time.Now().Add(timeout)
	for len(vm.boots()) <= vm.cuts {
		if vm.Exited() || time.Now().After(deadline) {
			return fmt.Errorf("%s: no new boot after the power cut", vm.Name)
		}
		time.Sleep(100 * time.Millisecond)
	}
	return vm.BootsAsExpected()
}
