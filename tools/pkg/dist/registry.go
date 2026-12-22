// SPDX-License-Identifier: Apache-2.0

// Package dist implements the normal-build distributable contract
// (MVP-BUILD-01, UVS-BUILD-01): the source-tracked supported-target
// registry, validation of the packages a VM build staged, and the atomic
// finalisation of repository-root dist/.
//
// A development distributable is UNSIGNED and NOT a production release.
// Nothing in this package signs, tags or publishes.
package dist

import (
	"bytes"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"os"
	"regexp"
	"slices"
	"strings"
)

// RegistryPath is the registry's path relative to the repository root.
const RegistryPath = "packaging/targets.json"

// Support states of a target. Only "required" targets are built; a
// "research" target is listed so it is never silently dropped from the
// roadmap, and it never counts as a supported distributable.
const (
	SupportRequired = "required"
	SupportResearch = "research"
)

// Target is one row of the supported-target registry.
type Target struct {
	ID       string   `json:"id"`
	OS       string   `json:"os"`
	Arch     string   `json:"arch"`
	ABI      string   `json:"abi,omitempty"`
	Profile  string   `json:"profile,omitempty"`
	Package  string   `json:"package,omitempty"`
	Artifact string   `json:"artifact,omitempty"`
	Builder  string   `json:"builder,omitempty"`
	Roles    []string `json:"roles,omitempty"`
	Smoke    string   `json:"smoke,omitempty"`
	Support  string   `json:"support"`
	Status   string   `json:"status,omitempty"`
	Reason   string   `json:"reason,omitempty"`
}

// Registry is the parsed supported-target registry.
type Registry struct {
	Schema    int      `json:"schema"`
	Revision  string   `json:"revision"`
	Authority string   `json:"authority"`
	Targets   []Target `json:"targets"`
	// SHA256 of the registry file's exact bytes (not part of the JSON).
	SHA256 string `json:"-"`
}

// Builders are the qualified VM builders this tool can run. A required
// target whose builder is not listed here makes every build fail (UAT-33):
// a target is never silently omitted.
var Builders = map[string]bool{
	"dev-vm-linux-x86_64": true,
}

var safeID = regexp.MustCompile(`^[a-z0-9][a-z0-9_-]{0,63}$`)
var safeArtifact = regexp.MustCompile(`^[A-Za-z0-9][A-Za-z0-9._{}-]{0,127}$`)

// LoadRegistry reads and validates the registry at path.
func LoadRegistry(path string) (*Registry, error) {
	data, err := os.ReadFile(path)
	if err != nil {
		return nil, fmt.Errorf("target registry: %w", err)
	}
	return ParseRegistry(data)
}

// ParseRegistry parses registry bytes strictly (unknown fields rejected)
// and validates them.
func ParseRegistry(data []byte) (*Registry, error) {
	dec := json.NewDecoder(bytes.NewReader(data))
	dec.DisallowUnknownFields()
	var r Registry
	if err := dec.Decode(&r); err != nil {
		return nil, fmt.Errorf("target registry: %w", err)
	}
	if dec.More() {
		return nil, fmt.Errorf("target registry: trailing data")
	}
	sum := sha256.Sum256(data)
	r.SHA256 = hex.EncodeToString(sum[:])
	if err := r.validate(); err != nil {
		return nil, fmt.Errorf("target registry: %w", err)
	}
	return &r, nil
}

func (r *Registry) validate() error {
	if err := r.validateHeader(); err != nil {
		return err
	}
	seen := map[string]bool{}
	required := 0
	for _, t := range r.Targets {
		if !safeID.MatchString(t.ID) {
			return fmt.Errorf("invalid target id %q", t.ID)
		}
		if seen[t.ID] {
			return fmt.Errorf("duplicate target id %q", t.ID)
		}
		seen[t.ID] = true
		if err := t.validateSupport(); err != nil {
			return err
		}
		if t.Support == SupportRequired {
			required++
		}
	}
	if required == 0 {
		return fmt.Errorf("no required target")
	}
	return nil
}

func (r *Registry) validateHeader() error {
	if r.Schema != 1 {
		return fmt.Errorf("unsupported schema %d", r.Schema)
	}
	if strings.TrimSpace(r.Revision) == "" {
		return fmt.Errorf("revision missing")
	}
	return nil
}

// validateSupport checks what the target's support state demands.
func (t Target) validateSupport() error {
	switch t.Support {
	case SupportRequired:
		return t.validateRequired()
	case SupportResearch:
		if t.Reason == "" {
			return fmt.Errorf("research target %s: reason missing", t.ID)
		}
		return nil
	}
	return fmt.Errorf("target %s: unknown support state %q", t.ID, t.Support)
}

// missingFields names the empty fields a required target must fill.
func (t Target) missingFields() []string {
	missing := []string{}
	for name, v := range map[string]string{
		"os": t.OS, "arch": t.Arch, "abi": t.ABI, "profile": t.Profile,
		"package": t.Package, "artifact": t.Artifact, "builder": t.Builder,
		"smoke": t.Smoke, "status": t.Status,
	} {
		if strings.TrimSpace(v) == "" {
			missing = append(missing, name)
		}
	}
	slices.Sort(missing)
	return missing
}

func (t Target) validateRequired() error {
	missing := t.missingFields()
	if len(missing) > 0 {
		return fmt.Errorf("required target %s: missing %s", t.ID, strings.Join(missing, ", "))
	}
	if t.Package != "tar.gz" || !strings.HasSuffix(t.Artifact, ".tar.gz") {
		return fmt.Errorf("required target %s: unsupported package %q", t.ID, t.Package)
	}
	if !strings.Contains(t.Artifact, "{version}") || !safeArtifact.MatchString(t.Artifact) {
		return fmt.Errorf("required target %s: invalid artifact pattern %q", t.ID, t.Artifact)
	}
	if t.Profile != "strict" {
		return fmt.Errorf("required target %s: profile %q (every release is strict)", t.ID, t.Profile)
	}
	if !Builders[t.Builder] {
		return fmt.Errorf("required target %s: no qualified builder %q (a target is never silently omitted)", t.ID, t.Builder)
	}
	return nil
}

// Required lists the required targets in registry order.
func (r *Registry) Required() []Target {
	var out []Target
	for _, t := range r.Targets {
		if t.Support == SupportRequired {
			out = append(out, t)
		}
	}
	return out
}

// Research lists the ids of research targets (never built, never counted).
func (r *Registry) Research() []string {
	var out []string
	for _, t := range r.Targets {
		if t.Support == SupportResearch {
			out = append(out, t.ID)
		}
	}
	return out
}

// ArtifactName is the target's package file name for a version.
func (t Target) ArtifactName(version string) string {
	return strings.ReplaceAll(t.Artifact, "{version}", version)
}

// RootDir is the single top-level directory inside the package.
func (t Target) RootDir(version string) string {
	return strings.TrimSuffix(t.ArtifactName(version), ".tar.gz")
}
