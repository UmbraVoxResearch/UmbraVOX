// SPDX-License-Identifier: Apache-2.0

package vmctl

import (
	"bufio"
	"fmt"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"time"
)

// YAMLSpec is the on-disk YAML representation of a VM definition.
type YAMLSpec struct {
	Name       string
	Tier       string
	Hypervisor string
	Resources  YAMLResources
	Network    YAMLNetwork
	Boot       YAMLBoot
	Display    string
}

// YAMLResources holds the resource allocation fields from a vm-def.
type YAMLResources struct {
	Fraction  int
	MinCores  int
	MinMemory int
}

// YAMLNetwork holds the network configuration from a vm-def.
type YAMLNetwork struct {
	Mode string
}

// YAMLBoot holds the boot configuration from a vm-def.
type YAMLBoot struct {
	Timeout  string
	NoReboot bool
}

// LoadSpec reads a YAML vm-def file and converts it to a VMSpec.
// It returns the VM name (from the "name:" field) alongside the spec.
func LoadSpec(path string) (string, *VMSpec, error) {
	ys, err := parseYAMLSpec(path)
	if err != nil {
		return "", nil, fmt.Errorf("load spec %s: %w", path, err)
	}
	spec, err := convertSpec(ys)
	if err != nil {
		return "", nil, err
	}
	return ys.Name, spec, nil
}

// LoadSpecDir reads all .yaml files in dir and returns a map keyed by VM name.
func LoadSpecDir(dir string) (map[string]*VMSpec, error) {
	entries, err := os.ReadDir(dir)
	if err != nil {
		return nil, fmt.Errorf("read spec dir %s: %w", dir, err)
	}
	specs := make(map[string]*VMSpec)
	for _, e := range entries {
		if e.IsDir() {
			continue
		}
		name := e.Name()
		if !strings.HasSuffix(name, ".yaml") && !strings.HasSuffix(name, ".yml") {
			continue
		}
		vmName, spec, err := LoadSpec(filepath.Join(dir, name))
		if err != nil {
			return nil, err
		}
		specs[vmName] = spec
	}
	return specs, nil
}

// parseYAMLSpec reads a simple YAML file into a YAMLSpec.
// It handles the flat key-value format used by vm-defs/ files:
// top-level scalars and one level of nesting (indented keys under
// a section header like "resources:").
func parseYAMLSpec(path string) (*YAMLSpec, error) {
	f, err := os.Open(path)
	if err != nil {
		return nil, err
	}
	defer f.Close()

	var ys YAMLSpec
	section := ""
	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		if err := ys.readLine(scanner.Text(), &section); err != nil {
			return nil, fmt.Errorf("%s: %w", path, err)
		}
	}
	if err := scanner.Err(); err != nil {
		return nil, fmt.Errorf("%s: scan: %w", path, err)
	}
	if ys.Name == "" {
		return nil, fmt.Errorf("%s: missing required field: name", path)
	}
	return &ys, nil
}

// readLine takes one line of the file; section is the header it stands under.
func (ys *YAMLSpec) readLine(line string, section *string) error {
	// Strip comments and trailing whitespace.
	if idx := strings.Index(line, " #"); idx >= 0 {
		line = line[:idx]
	}
	trimmed := strings.TrimSpace(line)
	if trimmed == "" || trimmed[0] == '#' {
		return nil
	}

	// Detect indentation: indented lines belong to the current section.
	indented := line != strings.TrimLeft(line, " \t")

	key, value, ok := splitKV(trimmed)
	if !ok {
		return nil
	}

	if indented {
		return ys.setNested(*section, key, value)
	}
	// Top-level key. If value is empty, it is a section header.
	if value == "" {
		*section = key
		return nil
	}
	*section = ""
	ys.setTopLevel(key, value)
	return nil
}

func (ys *YAMLSpec) setTopLevel(key, value string) {
	switch key {
	case "name":
		ys.Name = value
	case "tier":
		ys.Tier = value
	case "hypervisor":
		ys.Hypervisor = value
	case "display":
		ys.Display = value
	}
}

// setNested takes an indented key inside a section.
func (ys *YAMLSpec) setNested(section, key, value string) error {
	switch section {
	case "resources":
		return ys.setResource(key, value)
	case "network":
		if key == "mode" {
			ys.Network.Mode = value
		}
	case "boot":
		ys.setBoot(key, value)
	}
	return nil
}

func (ys *YAMLSpec) setResource(key, value string) error {
	var field *int
	switch key {
	case "fraction":
		field = &ys.Resources.Fraction
	case "min_cores":
		field = &ys.Resources.MinCores
	case "min_memory":
		field = &ys.Resources.MinMemory
	default:
		return nil
	}
	n, err := strconv.Atoi(value)
	if err != nil {
		return fmt.Errorf("resources.%s: %w", key, err)
	}
	*field = n
	return nil
}

func (ys *YAMLSpec) setBoot(key, value string) {
	switch key {
	case "timeout":
		ys.Boot.Timeout = value
	case "no_reboot":
		ys.Boot.NoReboot = value == "true"
	}
}

// splitKV splits "key: value" and returns (key, value, true).
// A section header "key:" returns (key, "", true).
// Lines without a colon return ("", "", false).
func splitKV(s string) (string, string, bool) {
	idx := strings.IndexByte(s, ':')
	if idx < 0 {
		return "", "", false
	}
	key := strings.TrimSpace(s[:idx])
	value := strings.TrimSpace(s[idx+1:])
	return key, value, true
}

// convertSpec transforms a parsed YAMLSpec into the runtime VMSpec.
func convertSpec(ys *YAMLSpec) (*VMSpec, error) {
	spec := &VMSpec{
		Resources: Resources{
			Fraction: ys.Resources.Fraction,
			MinCores: ys.Resources.MinCores,
			MinMemMB: ys.Resources.MinMemory,
		},
	}

	var err error
	if spec.Hypervisor, err = lookup(hypervisorNames, "hypervisor", ys.Hypervisor); err != nil {
		return nil, err
	}
	if spec.Display, err = lookup(displayNames, "display mode", ys.Display); err != nil {
		return nil, err
	}
	if spec.Network.Mode, err = lookup(networkNames, "network mode", ys.Network.Mode); err != nil {
		return nil, err
	}

	// Boot.
	if ys.Boot.Timeout != "" {
		d, err := time.ParseDuration(ys.Boot.Timeout)
		if err != nil {
			return nil, fmt.Errorf("boot.timeout: %w", err)
		}
		spec.Timeout = d
	}
	spec.NoReboot = ys.Boot.NoReboot

	return spec, nil
}

// The names a VM definition may use; "" is the default.
var (
	hypervisorNames = map[string]HypervisorType{
		"qemu": HypervisorQEMU, "firecracker": HypervisorFirecracker, "direct": HypervisorDirect, "": HypervisorDirect,
	}
	displayNames = map[string]DisplayMode{"gtk": DisplayGTK, "none": DisplayNone, "": DisplayNone}
	networkNames = map[string]NetworkMode{
		"user": NetworkUserMode, "tap": NetworkTAP, "none": NetworkNone, "": NetworkNone,
	}
)

func lookup[T any](names map[string]T, what, name string) (T, error) {
	value, ok := names[name]
	if !ok {
		return value, fmt.Errorf("unknown %s %q", what, name)
	}
	return value, nil
}
