// SPDX-License-Identifier: Apache-2.0
package disk

import (
	"bytes"
	"io"
	"os"
	"path/filepath"
	"testing"
	"testing/iotest"
	"time"
)

// denseImage is 4 MiB of data, 12 MiB of zeros, 4 MiB of data: the shape of
// an ext4 image (boot/start blocks, free space, tail).
func denseImage(t *testing.T) []byte {
	t.Helper()
	data := make([]byte, 0, 20<<20)
	for i := 0; i < 4<<20; i++ {
		data = append(data, byte(i*7+1))
	}
	data = append(data, make([]byte, 12<<20)...)
	for i := 0; i < 4<<20; i++ {
		data = append(data, byte(i*13+3))
	}
	return data
}

func TestCopySparse_LeavesZeroRunsUnallocated(t *testing.T) {
	dst := filepath.Join(t.TempDir(), "nixos.img")
	data := denseImage(t)
	n, err := CopySparse(dst, bytes.NewReader(data))
	if err != nil {
		t.Fatalf("CopySparse: %v", err)
	}
	if n != int64(len(data)) {
		t.Fatalf("length %d, want %d", n, len(data))
	}
	got, err := os.ReadFile(dst)
	if err != nil {
		t.Fatal(err)
	}
	if !bytes.Equal(got, data) {
		t.Fatal("content changed")
	}
	if alloc := AllocatedSize(dst); alloc > uint64(len(data))/2 {
		t.Fatalf("allocated %d bytes for %d bytes with 60%% zeros; not sparse", alloc, len(data))
	}
	if IsDense(dst) {
		t.Fatal("IsDense on a sparse file")
	}
}

func TestCopySparse_ExactMultipleOfBlockAndEmpty(t *testing.T) {
	dir := t.TempDir()
	for name, size := range map[string]int{"empty": 0, "block": sparseBlock, "block+1": sparseBlock + 1} {
		dst := filepath.Join(dir, name)
		n, err := CopySparse(dst, bytes.NewReader(make([]byte, size)))
		if err != nil || n != int64(size) {
			t.Fatalf("%s: n=%d err=%v", name, n, err)
		}
		if fi, _ := os.Stat(dst); fi.Size() != int64(size) {
			t.Fatalf("%s: size %d", name, fi.Size())
		}
	}
	if _, err := CopySparse(filepath.Join(dir, "empty"), bytes.NewReader(nil)); !os.IsExist(err) {
		t.Fatalf("overwriting an existing file must fail, got %v", err)
	}
}

// TestCopySparse_RejectsTruncatedStream: a reader that fails before io.EOF
// is an error, whether the cut falls inside the first block or after whole
// blocks, and the partial file is not left behind. io.ReadFull reported
// io.ErrUnexpectedEOF for this case exactly as for a short final block, so
// a truncated gzip used to be accepted as a complete image (TestAtomicGzip
// in the tool caught it).
func TestCopySparse_RejectsTruncatedStream(t *testing.T) {
	for _, tc := range []struct {
		name string
		data []byte
	}{
		{name: "inside first block", data: []byte("image")},
		{name: "after whole blocks", data: bytes.Repeat([]byte{7}, 3<<20)},
	} {
		t.Run(tc.name, func(t *testing.T) {
			dst := filepath.Join(t.TempDir(), "image")
			r := io.MultiReader(bytes.NewReader(tc.data), iotest.ErrReader(io.ErrUnexpectedEOF))
			n, err := CopySparse(dst, r)
			if err != io.ErrUnexpectedEOF {
				t.Fatalf("truncated stream: err=%v, want %v", err, io.ErrUnexpectedEOF)
			}
			if n != int64(len(tc.data)) {
				t.Fatalf("counted %d bytes, want %d", n, len(tc.data))
			}
			if _, statErr := os.Stat(dst); !os.IsNotExist(statErr) {
				t.Fatalf("partial file left behind: %v", statErr)
			}
		})
	}
	// A stream that ends cleanly with a short final block is still complete.
	dst := filepath.Join(t.TempDir(), "complete")
	r := io.MultiReader(bytes.NewReader([]byte("image")), iotest.ErrReader(io.EOF))
	if n, err := CopySparse(dst, r); err != nil || n != 5 {
		t.Fatalf("complete stream: n=%d err=%v", n, err)
	}
}

func TestSparsify_FreesZeroBlocksWithoutChangingContent(t *testing.T) {
	path := filepath.Join(t.TempDir(), "nixos.img")
	data := denseImage(t)
	if err := os.WriteFile(path, data, 0o644); err != nil {
		t.Fatal(err)
	}
	if !IsDense(path) {
		t.Skip("filesystem already stores this file sparsely")
	}
	freed, ok, err := Sparsify(path)
	if err != nil {
		if ok {
			t.Skipf("hole punching unsupported here: %v", err)
		}
		t.Fatal(err)
	}
	if freed < 10<<20 {
		t.Fatalf("freed %d bytes, want >= %d", freed, 10<<20)
	}
	checkSparsified(t, path, data)
}

func checkSparsified(t *testing.T, path string, data []byte) {
	t.Helper()
	got, err := os.ReadFile(path)
	if err != nil {
		t.Fatal(err)
	}
	if !bytes.Equal(got, data) {
		t.Fatal("content changed")
	}
	if again, _, err := Sparsify(path); err != nil || again != 0 {
		t.Fatalf("second pass: freed=%d err=%v, want idempotent", again, err)
	}
}

func TestSparsify_RejectsDirectory(t *testing.T) {
	if _, _, err := Sparsify(t.TempDir()); err == nil {
		t.Fatal("expected an error for a directory")
	}
}

func TestRequired_Breakdown(t *testing.T) {
	need, parts := Required(RuntimeImageBudget, 0)
	if want := RuntimeImageBudget.Image + RuntimeImageBudget.Archive + RuntimeImageBudget.Margin + ScratchColdBudget; need != want {
		t.Fatalf("cold need %d, want %d", need, want)
	}
	if len(parts) != 4 {
		t.Fatalf("%d breakdown lines", len(parts))
	}
	warm, _ := Required(RuntimeImageBudget, 1)
	if warm != need-(ScratchColdBudget-ScratchWarmBudget) {
		t.Fatalf("warm need %d", warm)
	}
	if dev, _ := Required(DevImageBudget, 0); dev <= need {
		t.Fatalf("dev image build must need more than runtime: %d vs %d", dev, need)
	}
	if !ScratchExceeded(ScratchKeepBudget+1) || ScratchExceeded(ScratchKeepBudget) {
		t.Fatal("ScratchExceeded boundary")
	}
}

func TestSpaceWatch_Check(t *testing.T) {
	free := uint64(50 * GB)
	scratch := uint64(1 * GB)
	w := SpaceWatch{
		Free:             func(string) uint64 { return free },
		ScratchAllocated: func(string) uint64 { return scratch },
		RepoRoot:         "/repo",
		ScratchPath:      "/repo/build/vm/nix-cache.qcow2",
	}
	if r := w.Check(); r != "" {
		t.Fatalf("within budget, got %q", r)
	}
	free = HostFreeFloor
	if r := w.Check(); r != "" {
		t.Fatalf("exactly at the floor still has the floor left, got %q", r)
	}
	free = HostFreeFloor - 1
	if r := w.Check(); r == "" || !bytes.Contains([]byte(r), []byte("floor")) {
		t.Fatalf("below the floor must abort, got %q", r)
	}
	free = 0
	if r := w.Check(); r == "" || !bytes.Contains([]byte(r), []byte("cannot determine")) {
		t.Fatalf("unknown free space must fail closed, got %q", r)
	}
	scratch = ScratchHardCap + 1
	if r := w.Check(); r == "" {
		t.Fatal("scratch cap must abort")
	}
}

func TestSpaceWatch_AbortsContextAndReportsReason(t *testing.T) {
	free := uint64(50 * GB)
	w := SpaceWatch{
		Free:             func(string) uint64 { return free },
		ScratchAllocated: func(string) uint64 { return 0 },
		Interval:         5 * time.Millisecond,
	}
	watched, stop := w.Start(t.Context())
	free = HostFreeFloor - 1 // host runs dry
	select {
	case <-watched.Done():
	case <-time.After(5 * time.Second):
		stop()
		t.Fatal("watch never fired")
	}
	if r := stop(); r == "" || !bytes.Contains([]byte(r), []byte("floor")) {
		t.Fatalf("reason %q", r)
	}
	if t.Context().Err() != nil {
		t.Fatal("parent context must survive")
	}
}

func TestSpaceWatch_StopWithoutAbort(t *testing.T) {
	w := SpaceWatch{
		Free:             func(string) uint64 { return 1 << 40 },
		ScratchAllocated: func(string) uint64 { return 0 },
		Interval:         time.Millisecond,
	}
	_, stop := w.Start(t.Context())
	if r := stop(); r != "" {
		t.Fatalf("reason %q", r)
	}
}

func TestPrepareTmpDir_SweepsStaleEntriesAndKeepsFreshOnes(t *testing.T) {
	dir := filepath.Join(t.TempDir(), "tmp")
	if n, err := PrepareTmpDir(filepath.Join(dir, "never")); n != 0 || err != nil {
		t.Fatalf("creating a nested dir: n=%d err=%v", n, err)
	}
	makeStaleEntries(t, dir)
	// "never" (created by the nested call above), two stale files and one
	// stale directory tree.
	n, err := PrepareTmpDir(dir)
	if err != nil || n != 4 {
		t.Fatalf("n=%d err=%v, want 4", n, err)
	}
	entries, _ := os.ReadDir(dir)
	if len(entries) != 0 {
		t.Fatalf("%d entries left", len(entries))
	}
	sweepFresh(t, dir)
}

func makeStaleEntries(t *testing.T, dir string) {
	t.Helper()
	stale := []string{"vm-overlay.1.qcow2", "uv-source.1.2.ext2"}
	for _, s := range stale {
		if err := os.WriteFile(filepath.Join(dir, s), []byte("x"), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	if err := os.MkdirAll(filepath.Join(dir, "uv-src.1", "sub"), 0o755); err != nil {
		t.Fatal(err)
	}
}

func sweepFresh(t *testing.T, dir string) {
	t.Helper()
	if err := os.WriteFile(filepath.Join(dir, "fresh"), []byte("x"), 0o644); err != nil {
		t.Fatal(err)
	}
	if n, _ := PrepareTmpDir(dir); n != 1 {
		t.Fatalf("second sweep n=%d", n)
	}
	if n, err := PrepareTmpDir(dir); n != 0 || err != nil {
		t.Fatalf("empty dir: n=%d err=%v", n, err)
	}
}

func TestAllocatedSize_SumsTreeAndCountsZeroForMissing(t *testing.T) {
	dir := t.TempDir()
	if AllocatedSize(filepath.Join(dir, "missing")) != 0 {
		t.Fatal("missing path must be 0")
	}
	data := denseImage(t)
	if err := os.WriteFile(filepath.Join(dir, "a.img"), data, 0o644); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, "b.img"), data[:1<<20], 0o644); err != nil {
		t.Fatal(err)
	}
	if got := AllocatedSize(dir); got != AllocatedSize(filepath.Join(dir, "a.img"))+AllocatedSize(filepath.Join(dir, "b.img")) {
		t.Fatalf("tree size %d", got)
	}
}

func TestSizeString(t *testing.T) {
	for in, want := range map[uint64]string{0: "0MB", 512 << 20: "512MB", GB: "1.0GB", 27 * GB: "27GB", 100 * GB: "100GB"} {
		if got := SizeString(in); got != want {
			t.Errorf("SizeString(%d) = %s, want %s", in, got, want)
		}
	}
}
