// SPDX-License-Identifier: Apache-2.0
package main

import (
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/repo"
)

// generatedSBOM writes the SBOM of the repository into a temporary directory.
func generatedSBOM(t *testing.T) (root, path string, bom cdxBOM) {
	t.Helper()
	root, err := repo.Root()
	if err != nil {
		t.Fatal(err)
	}
	path = filepath.Join(t.TempDir(), "sbom.cdx.json")
	bom, err = writeSBOM(root, path)
	if err != nil {
		t.Fatal(err)
	}
	return root, path, bom
}

func wantSBOMError(t *testing.T, root, path, want string) {
	t.Helper()
	if _, err := verifySBOM(root, path); err == nil || !strings.Contains(err.Error(), want) {
		t.Errorf("verifySBOM = %v, want an error holding %q", err, want)
	}
}

func TestSBOMFreshFilePasses(t *testing.T) {
	root, path, _ := generatedSBOM(t)
	// Repeated: the generation has no random order.
	for i := 0; i < 20; i++ {
		if _, err := verifySBOM(root, path); err != nil {
			t.Fatal(err)
		}
	}
}

func TestSBOMMissingOrUnreadableFails(t *testing.T) {
	root, path, _ := generatedSBOM(t)
	wantSBOMError(t, root, path+".absent", "missing or unreadable")
	// A directory in its place cannot be read, also by root.
	wantSBOMError(t, root, filepath.Dir(path), "unreadable")
	if err := os.WriteFile(path, []byte("{"), 0o644); err != nil {
		t.Fatal(err)
	}
	wantSBOMError(t, root, path, "not valid JSON")
}

func TestSBOMStaleFails(t *testing.T) {
	root, path, bom := generatedSBOM(t)
	old := time.Now().Add(-8 * 24 * time.Hour)
	if err := os.Chtimes(path, old, old); err != nil {
		t.Fatal(err)
	}
	wantSBOMError(t, root, path, "days old")

	// A fresh file that differs from the checkout in one component's version,
	// or lacks one component, is stale whatever its age.
	for _, change := range []func(*cdxBOM){
		func(b *cdxBOM) { b.Components[0].Version += ".1" },
		func(b *cdxBOM) { b.Components = b.Components[1:] },
		func(b *cdxBOM) { b.Metadata.Component.Version = "v0.0.0" },
	} {
		other := bom
		other.Components = append([]cdxComp(nil), bom.Components...)
		change(&other)
		if sameSBOM(bom, other) {
			t.Fatal("the change is not seen")
		}
		writeJSON(t, path, other)
		wantSBOMError(t, root, path, "stale")
	}
}

// A checkout whose inputs cannot be read gives no SBOM, and no file that a
// gate could take for one.
func TestSBOMGenerationFails(t *testing.T) {
	empty := t.TempDir()
	path := filepath.Join(empty, "build", "sbom.cdx.json")
	if _, err := writeSBOM(empty, path); err == nil {
		t.Fatal("an empty checkout gave an SBOM")
	}
	if _, err := os.Stat(path); !os.IsNotExist(err) {
		t.Errorf("a file was written: %v", err)
	}
	for _, scan := range []func(string) ([]cdxComp, error){scanCabalFreeze, scanGoMod, scanFlakeLock} {
		if _, err := scan(empty); err == nil {
			t.Error("a missing input was not an error")
		}
	}
	_, good, _ := generatedSBOM(t)
	wantSBOMError(t, empty, good, "cannot generate")
}

func writeJSON(t *testing.T, path string, v any) {
	t.Helper()
	data, err := json.Marshal(v)
	if err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, data, 0o644); err != nil {
		t.Fatal(err)
	}
}
