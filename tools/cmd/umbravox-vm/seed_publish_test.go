// SPDX-License-Identifier: Apache-2.0
package main

import (
	"net/http"
	"path/filepath"
	"strings"
	"testing"
)

// An empty or short sidecar is an error, not a crash.
func TestCheckPackedSeedRefusesABadSidecar(t *testing.T) {
	for _, sidecar := range []string{"", " \n", "abc  umbravox-builder.img.gz\n", strings.Repeat("z", 64)} {
		root := t.TempDir()
		writeFiles(t, root, map[string]string{
			filepath.Join("build", "release", "umbravox-builder.img.gz"):        "seed",
			filepath.Join("build", "release", "umbravox-builder.img.gz.sha256"): sidecar,
		})
		if err := checkPackedSeed(root); err == nil || !strings.Contains(err.Error(), "sidecar") {
			t.Errorf("sidecar %q: error %v", sidecar, err)
		}
	}
}

type refuseTransport struct{ t *testing.T }

func (r refuseTransport) RoundTrip(q *http.Request) (*http.Response, error) {
	r.t.Errorf("a request was made: %s %s", q.Method, q.URL)
	return nil, http.ErrHandlerTimeout
}

// A commit id that is not one is refused before GitHub is asked anything.
func TestCreateSeedReleaseRefusesAShortCommit(t *testing.T) {
	g := &seedGitHub{token: "t", client: &http.Client{Transport: refuseTransport{t}}}
	for _, commit := range []string{"", "abc123"} {
		if _, err := g.createSeedRelease("seed-2099.01.01", commit); err == nil || !strings.Contains(err.Error(), "commit") {
			t.Errorf("commit %q: error %v", commit, err)
		}
	}
}
