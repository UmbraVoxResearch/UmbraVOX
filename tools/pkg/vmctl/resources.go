// SPDX-License-Identifier: Apache-2.0

package vmctl

import (
	"bufio"
	"os"
	"runtime"
	"strconv"
	"strings"
)

// ReadHostMemoryMB reads total host memory from /proc/meminfo.
// Returns 8192 as a fallback on non-Linux or read failure.
func ReadHostMemoryMB() int {
	f, err := os.Open("/proc/meminfo")
	if err != nil {
		return 8192
	}
	defer f.Close()

	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		line := scanner.Text()
		if strings.HasPrefix(line, "MemTotal:") {
			fields := strings.Fields(line)
			if len(fields) >= 2 {
				kb, err := strconv.Atoi(fields[1])
				if err == nil {
					return kb / 1024
				}
			}
		}
	}
	return 8192
}

// ResolveResources fills in zero-valued fields in r based on host resources.
// If Fraction is zero it defaults to 50 (percent). Cores and MemoryMB are
// clamped to MinCores/MinMemMB floors (which themselves default to 1/256).
//
// The UMBRAVOX_VM_MEM_MB and UMBRAVOX_VM_CORES environment variables, when
// set to positive integers, override the resolved guest memory and core
// counts (floors still apply).  They let an operator right-size the guest on
// a host that also runs other resident workloads: a guest sized at a fixed
// fraction of MemTotal can starve the host until the OOM killer takes QEMU,
// losing the whole build.  The per-run override keeps vm-defs portable.
func ResolveResources(r Resources) Resources {
	frac := percent(r.Fraction)

	hostCores := runtime.NumCPU()
	hostMem := ReadHostMemoryMB()

	out := r

	if out.Cores <= 0 {
		out.Cores = hostCores * frac / 100
	}
	if out.MemoryMB <= 0 {
		out.MemoryMB = hostMem * frac / 100
	}

	out.Cores = envOverride("UMBRAVOX_VM_CORES", out.Cores)
	out.MemoryMB = envOverride("UMBRAVOX_VM_MEM_MB", out.MemoryMB)

	// Apply caller-specified floors (with sane absolute minimums).
	out.Cores = atLeast(out.Cores, out.MinCores, 1)
	out.MemoryMB = atLeast(out.MemoryMB, out.MinMemMB, 256)

	out.Fraction = frac
	return out
}

// percent makes a fraction a percentage, 50 when unset.
func percent(frac int) int {
	if frac <= 0 {
		return 50
	}
	return min(frac, 100)
}

// envOverride returns the variable when it is a positive integer, else value.
func envOverride(name string, value int) int {
	if v, err := strconv.Atoi(os.Getenv(name)); err == nil && v > 0 {
		return v
	}
	return value
}

func atLeast(value, floor, absolute int) int {
	if floor <= 0 {
		floor = absolute
	}
	return max(value, floor)
}
