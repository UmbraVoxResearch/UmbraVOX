// SPDX-License-Identifier: Apache-2.0
//
// Sparse raw disk images.
//
// Every raw image this project materialises on the host (the dev VM image,
// the runtime image and the downloaded builder seed) is an ext4 filesystem
// that is mostly free space. Measured 2026-12-05: 64% of the 27GB dev image
// and 53% of the 3.6GB builder image are zero blocks. Written densely those
// zeros cost the full apparent size on the host; written sparsely they cost
// nothing and read back as zeros either way.

package disk

import (
	"bytes"
	"errors"
	"fmt"
	"io"
	"os"
)

// sparseBlock is the zero-run granularity used by CopySparse and Sparsify.
// Filesystems and qcow2 allocate in units far smaller than this, so 1 MiB
// keeps the extent count tiny while losing at most a few MiB per image.
const sparseBlock = 1 << 20

var zeroBlock [sparseBlock]byte

// ErrPunchUnsupported is returned by Sparsify when the filesystem holding the
// file cannot de-allocate blocks in place.
var ErrPunchUnsupported = errors.New("filesystem does not support hole punching")

func isZero(b []byte) bool {
	return bytes.Equal(b, zeroBlock[:len(b)])
}

// CopySparse copies r into a new regular file at dst, writing only non-zero
// blocks and leaving zero runs unallocated. The file has exactly the length
// of the stream. dst must not exist. A reader that fails before reporting
// io.EOF is an error and the partial file is removed: a truncated archive
// must never be installed as a complete image.
func CopySparse(dst string, r io.Reader) (int64, error) {
	f, err := os.OpenFile(dst, os.O_WRONLY|os.O_CREATE|os.O_EXCL, 0o644)
	if err != nil {
		return 0, err
	}
	defer f.Close()
	done := false
	defer func() {
		if !done {
			os.Remove(dst)
		}
	}()

	buf := make([]byte, sparseBlock)
	var pos int64
	for {
		// Plain Read semantics, as io.Copy applies them: the data of a read
		// that also reports an error is written first, and only io.EOF ends
		// the stream. io.ReadFull is wrong here: it reports
		// io.ErrUnexpectedEOF for the short final block of a complete stream
		// and for a stream that was cut short alike (a gzip member missing
		// its trailer, measured), so the two cannot be told apart by its
		// error.
		n, rerr := r.Read(buf)
		if n > 0 {
			if !isZero(buf[:n]) {
				if _, werr := f.WriteAt(buf[:n], pos); werr != nil {
					return pos, werr
				}
			}
			pos += int64(n)
		}
		if rerr == io.EOF {
			break
		}
		if rerr != nil {
			return pos, rerr
		}
	}
	if err := f.Truncate(pos); err != nil {
		return pos, err
	}
	if err := f.Sync(); err != nil {
		return pos, err
	}
	done = true
	return pos, nil
}

// Sparsify de-allocates zero blocks of an existing regular file in place and
// returns the bytes freed on the host filesystem. Content and apparent size
// are unchanged. The second result is false when the filesystem cannot punch
// holes (ErrPunchUnsupported), in which case the file is left untouched.
func Sparsify(path string) (freed uint64, ok bool, err error) {
	f, err := os.OpenFile(path, os.O_RDWR, 0)
	if err != nil {
		return 0, false, err
	}
	defer f.Close()
	fi, err := f.Stat()
	if err != nil {
		return 0, false, err
	}
	if !fi.Mode().IsRegular() {
		return 0, false, fmt.Errorf("Sparsify: %s is not a regular file", path)
	}
	size := fi.Size()
	before := allocated(fi)

	buf := make([]byte, sparseBlock)
	runStart := int64(-1)
	for pos := int64(0); pos < size; {
		n, rerr := f.ReadAt(buf, pos)
		if rerr != nil && rerr != io.EOF {
			return 0, false, rerr
		}
		if n == 0 {
			break
		}
		if isZero(buf[:n]) {
			if runStart < 0 {
				runStart = pos
			}
		} else if runStart >= 0 {
			if err := punch(f, runStart, pos-runStart); err != nil {
				return 0, false, err
			}
			runStart = -1
		}
		pos += int64(n)
	}
	if runStart >= 0 {
		if err := punch(f, runStart, size-runStart); err != nil {
			return 0, false, err
		}
	}
	if after := AllocatedSize(path); before > after {
		return before - after, true, nil
	}
	return 0, true, nil
}

// IsDense reports whether a file has essentially no holes: allocated size at
// least 90% of apparent size. It cannot tell zeros from data, so it is only a
// hint that Sparsify is worth running.
func IsDense(path string) bool {
	fi, err := os.Lstat(path)
	if err != nil || !fi.Mode().IsRegular() || fi.Size() == 0 {
		return false
	}
	return allocated(fi) >= uint64(fi.Size())*9/10
}
