// SPDX-License-Identifier: Apache-2.0
//go:build !linux

package disk

import "os"

// allocated falls back to the apparent size where st_blocks is unavailable.
func allocated(fi os.FileInfo) uint64 {
	return uint64(fi.Size())
}

// FreeSpace is unavailable off Linux; callers treat 0 as unknown.
func FreeSpace(string) uint64 { return 0 }

func punch(*os.File, int64, int64) error { return ErrPunchUnsupported }
