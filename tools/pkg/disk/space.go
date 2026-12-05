// SPDX-License-Identifier: Apache-2.0
//
// Host disk accounting for image builds inside the builder VM.
//
// Evidence, 2026-12-05, 232GB host: a cold runtime-image build grew
// build/vm/nix-cache.qcow2 by ~35GB in 35 minutes and the host hit ENOSPC
// before the builder finished, although the preflight of the time ("35GB
// free") had passed. The scratch disk is a persistent qcow2 cache that
// nothing compacted or garbage-collected, and the dev image sat 27GB dense
// on disk although 17GB of it were zeros.

package disk

import (
	"context"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"sync"
	"time"
)

// GB is the unit the budgets below are written in (binary, as df reports).
const GB uint64 = 1 << 30

const (
	// ScratchColdBudget is the host space a builder VM needs for its scratch
	// disk when no usable scratch cache exists: the seed store copy, the
	// fetched closure (10.4GiB unpacked), the 286 derivations built from
	// source, the image's staging root and the image itself. Measured on
	// the dev image build of 2026-12-05: 52GB at the end, 41GB when the
	// first attempt ran the host out of space.
	ScratchColdBudget = 60 * GB
	// ScratchWarmBudget is the scratch growth still expected when a scratch
	// cache under ScratchKeepBudget exists.
	ScratchWarmBudget = 15 * GB
	// ScratchKeepBudget is the on-disk size above which a scratch cache is
	// discarded after a build by a seed that can reuse it. Such a seed also
	// trims, so a cache above this size has more than a dependency closure
	// in it.
	ScratchKeepBudget = 30 * GB
	// ScratchHardCap aborts a running builder whose scratch disk grows past
	// this: the build is larger than any budgeted one (the disk is 100GB
	// virtual) and the host is next.
	ScratchHardCap = 80 * GB
	// HostFreeFloor aborts a running builder when host free space drops below
	// this, so the guest fails on its own I/O errors instead of the host
	// running dry for everything else.
	HostFreeFloor = 4 * GB
)

// ImageBudget is the host space the artefacts of one image build occupy at
// the peak, while the compressed copy and the image coexist.
type ImageBudget struct {
	Image   uint64 // decompressed image under build/vm
	Archive uint64 // compressed copy in build/vm-output during extraction
	Margin  uint64 // source disk, overlay, logs
}

// DevImageBudget sizes the dev image build. The image is 26.96GB apparent
// but 64% zeros; written sparsely it occupies 9.6GB (measured), so the
// budget is the on-disk figure plus slack. The compressed copy measured
// 2.35GB; 5GB leaves room for a denser toolchain.
var DevImageBudget = ImageBudget{Image: 12 * GB, Archive: 5 * GB, Margin: 5 * GB}

// RuntimeImageBudget sizes the runtime image build (never completed on this
// host; the image is expected well under 6GB).
var RuntimeImageBudget = ImageBudget{Image: 6 * GB, Archive: 3 * GB, Margin: 5 * GB}

// SeedBudget sizes the builder seed build: a small NixOS system whose
// closure is mostly substituted (3.6GB image, 576MB gzipped when published).
var SeedBudget = ImageBudget{Image: 4 * GB, Archive: 2 * GB, Margin: 5 * GB}

// Required returns the free host space an image build needs, given the
// on-disk size of the existing scratch cache (0 when there is none), plus a
// breakdown for the user.
func Required(b ImageBudget, scratchOnDisk uint64) (need uint64, parts []string) {
	scratch, label := ScratchColdBudget, "scratch disk, cold build"
	if scratchOnDisk > 0 {
		scratch, label = ScratchWarmBudget, "scratch disk growth, cache present"
	}
	need = b.Image + b.Archive + b.Margin + scratch
	parts = []string{
		fmt.Sprintf("%-32s %s", label, SizeString(scratch)),
		fmt.Sprintf("%-32s %s", "image (build/vm)", SizeString(b.Image)),
		fmt.Sprintf("%-32s %s", "compressed copy (vm-output)", SizeString(b.Archive)),
		fmt.Sprintf("%-32s %s", "source disk, overlay, margin", SizeString(b.Margin)),
	}
	return need, parts
}

// ScratchExceeded reports whether a scratch cache of on-disk size n is over
// the keep budget.
func ScratchExceeded(n uint64) bool { return n > ScratchKeepBudget }

// AllocatedSize returns the bytes path occupies on its filesystem: st_blocks
// for regular files, summed over a directory tree. Sparse files therefore
// report less than their apparent size, which is the number that matters when
// asking what a cleanup frees.
func AllocatedSize(path string) uint64 {
	fi, err := os.Lstat(path)
	if err != nil {
		return 0
	}
	if !fi.IsDir() {
		return allocated(fi)
	}
	var total uint64
	filepath.WalkDir(path, func(_ string, d fs.DirEntry, err error) error {
		if err != nil {
			return nil
		}
		if info, infoErr := d.Info(); infoErr == nil && !info.IsDir() {
			total += allocated(info)
		}
		return nil
	})
	return total
}

// SizeString renders a byte count as a compact binary size.
func SizeString(b uint64) string {
	switch {
	case b >= 100*GB:
		return fmt.Sprintf("%dGB", b/GB)
	case b >= 10*GB:
		return fmt.Sprintf("%.0fGB", float64(b)/float64(GB))
	case b >= GB:
		return fmt.Sprintf("%.1fGB", float64(b)/float64(GB))
	default:
		return fmt.Sprintf("%dMB", b/(1<<20))
	}
}

// SpaceWatch aborts a builder VM when the host runs low on space. The
// builder's scratch qcow2 grows with every store path the guest writes and
// the guest cannot see the host filesystem, so only the host can stop it.
type SpaceWatch struct {
	// Free and ScratchAllocated are injectable for tests; nil uses the
	// filesystem.
	Free             func(path string) uint64
	ScratchAllocated func(path string) uint64
	// Logf receives one line per abort; nil discards.
	Logf func(format string, args ...any)

	RepoRoot    string
	ScratchPath string
	FreeFloor   uint64        // default HostFreeFloor
	ScratchCap  uint64        // default ScratchHardCap
	Interval    time.Duration // default 10s

	mu     sync.Mutex
	reason string
}

// Check returns the reason to abort the builder, or "" while within budget.
func (w *SpaceWatch) Check() string {
	free := w.Free
	if free == nil {
		free = FreeSpace
	}
	switch f := free(w.RepoRoot); {
	case f == 0:
		return "cannot determine host free space; aborting the builder VM (fail closed)"
	case f < w.floor():
		return fmt.Sprintf("host free space %s is below the %s floor; aborting the builder VM to protect the host",
			SizeString(f), SizeString(w.floor()))
	}
	scratch := w.ScratchAllocated
	if scratch == nil {
		scratch = AllocatedSize
	}
	if s := scratch(w.ScratchPath); s > w.cap() {
		return fmt.Sprintf("scratch disk %s exceeds the %s cap; aborting the builder VM", SizeString(s), SizeString(w.cap()))
	}
	return ""
}

func (w *SpaceWatch) floor() uint64 {
	if w.FreeFloor == 0 {
		return HostFreeFloor
	}
	return w.FreeFloor
}

func (w *SpaceWatch) cap() uint64 {
	if w.ScratchCap == 0 {
		return ScratchHardCap
	}
	return w.ScratchCap
}

// Start watches the host until Stop. The returned context is cancelled when
// Check reports a reason (which kills QEMU through exec.CommandContext); the
// stop function ends the watch and returns that reason, "" when none.
func (w *SpaceWatch) Start(ctx context.Context) (context.Context, func() string) {
	interval := w.Interval
	if interval <= 0 {
		interval = 10 * time.Second
	}
	watched, cancel := context.WithCancel(ctx)
	done := make(chan struct{})
	ticker := time.NewTicker(interval)
	go func() {
		defer ticker.Stop()
		defer close(done)
		for {
			select {
			case <-watched.Done():
				return
			case <-ticker.C:
				if reason := w.Check(); reason != "" {
					w.mu.Lock()
					w.reason = reason
					w.mu.Unlock()
					if w.Logf != nil {
						w.Logf("%s", reason)
					}
					cancel()
					return
				}
			}
		}
	}()
	stop := func() string {
		cancel()
		<-done
		w.mu.Lock()
		defer w.mu.Unlock()
		return w.reason
	}
	return watched, stop
}
