// SPDX-License-Identifier: Apache-2.0
package disk

import (
	"os"
	"path/filepath"
)

// PrepareTmpDir ensures dir exists and is empty, returning the number of
// stale entries removed.
//
// It is called at the start of every stateful VM command. Those commands run
// under the per-checkout ./uv flock, so when it runs no other VM command is
// active in this checkout and anything already in dir belongs to a run that
// was killed before its cleanup (observed 2026-12-05: ~1GB of uv-source.*,
// vm-overlay.* and uv-proxy.* left behind by an ENOSPC-hung builder).
//
// Callers must invoke it before creating anything in dir themselves.
func PrepareTmpDir(dir string) (int, error) {
	if err := os.MkdirAll(dir, 0o755); err != nil { // #nosec G301 -- per-checkout scratch directory
		return 0, err
	}
	entries, err := os.ReadDir(dir)
	if err != nil {
		return 0, err
	}
	removed := 0
	for _, e := range entries {
		if err := os.RemoveAll(filepath.Join(dir, e.Name())); err != nil {
			return removed, err
		}
		removed++
	}
	return removed, nil
}
