// SPDX-License-Identifier: Apache-2.0
package disk

import (
	"fmt"
	"os"
	"syscall"
)

// allocated returns the bytes a file occupies on its filesystem (st_blocks).
func allocated(fi os.FileInfo) uint64 {
	if st, ok := fi.Sys().(*syscall.Stat_t); ok {
		return uint64(st.Blocks) * 512
	}
	return uint64(fi.Size())
}

// FreeSpace returns the bytes available to unprivileged users on the
// filesystem holding path, or 0 when it cannot be determined.
func FreeSpace(path string) uint64 {
	var st syscall.Statfs_t
	if err := syscall.Statfs(path, &st); err != nil {
		return 0
	}
	return uint64(st.Bavail) * uint64(st.Bsize)
}

// punch de-allocates [off, off+length) of f, clipped to filesystem block
// boundaries so the operation is valid on any block size up to 4096.
func punch(f *os.File, off, length int64) error {
	const (
		keepSize  = 0x01 // FALLOC_FL_KEEP_SIZE
		punchHole = 0x02 // FALLOC_FL_PUNCH_HOLE
		block     = 4096
	)
	start := off
	if rem := start % block; rem != 0 {
		start += block - rem
	}
	end := (off + length) / block * block
	if end <= start {
		return nil // shorter than one block: not worth an extent change
	}
	_, _, errno := syscall.Syscall6(syscall.SYS_FALLOCATE, f.Fd(),
		keepSize|punchHole, uintptr(start), uintptr(end-start), 0, 0)
	if errno != 0 {
		if errno == syscall.EOPNOTSUPP || errno == syscall.ENOTSUP || errno == syscall.EINVAL {
			return fmt.Errorf("%w: %s: %v", ErrPunchUnsupported, f.Name(), errno)
		}
		return fmt.Errorf("fallocate punch hole %s: %w", f.Name(), errno)
	}
	return nil
}
