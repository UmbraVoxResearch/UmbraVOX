// SPDX-License-Identifier: Apache-2.0
package vmctl

import (
	"context"
	"fmt"
	"io"
	"os"
	"strconv"
	"strings"
)

// ClearGuestStatus removes stale evidence before boot. A configured status
// file is mandatory evidence, not a best-effort hint. Callers must serialize
// access to shared output directories and caches.
func ClearGuestStatus(path string) error {
	if path == "" {
		return nil
	}
	if err := os.Remove(path); err != nil && !os.IsNotExist(err) {
		return fmt.Errorf("clear guest status: %w", err)
	}
	return nil
}

// ReadGuestStatus accepts a single decimal process exit status (0..255).
// A successful hypervisor exit cannot substitute for missing guest evidence.
func ReadGuestStatus(ctx context.Context, path string, runErr error) (int, error) {
	if err := ctx.Err(); err != nil {
		return 1, fmt.Errorf("guest interrupted: %w", err)
	}
	if runErr != nil {
		return 1, fmt.Errorf("hypervisor did not exit cleanly: %w", runErr)
	}
	data, err := readStatusFile(path)
	if err != nil {
		return 1, err
	}
	return parseStatus(strings.TrimSpace(string(data)))
}

// readStatusFile reads a status file of at most 16 bytes.
func readStatusFile(path string) ([]byte, error) {
	info, err := os.Lstat(path)
	if err != nil {
		return nil, fmt.Errorf("stat required guest status: %w", err)
	}
	if !info.Mode().IsRegular() || info.Size() > 16 {
		return nil, fmt.Errorf("guest status must be a small regular file")
	}
	f, err := os.Open(path)
	if err != nil {
		return nil, fmt.Errorf("open guest status: %w", err)
	}
	defer f.Close()
	data, err := io.ReadAll(io.LimitReader(f, 17))
	if err != nil {
		return nil, fmt.Errorf("read required guest status: %w", err)
	}
	if len(data) > 16 {
		return nil, fmt.Errorf("oversize guest status")
	}
	return data, nil
}

func parseStatus(raw string) (int, error) {
	if raw == "" {
		return 1, fmt.Errorf("empty guest status")
	}
	for _, c := range raw {
		if c < '0' || c > '9' {
			return 1, fmt.Errorf("malformed guest status")
		}
	}
	code, err := strconv.Atoi(raw)
	if err != nil || code > 255 {
		return 1, fmt.Errorf("guest status out of range")
	}
	return code, nil
}
