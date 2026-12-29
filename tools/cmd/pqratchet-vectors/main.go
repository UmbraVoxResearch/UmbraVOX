// SPDX-License-Identifier: Apache-2.0

// Command pqratchet-vectors makes and checks the vectors of the post-quantum
// ratchet: "generate" writes JSON to standard output, "check FILE" verifies.
package main

import (
	"encoding/json"
	"errors"
	"fmt"
	"os"

	"github.com/UmbraVoxResearch/UmbraVOX/tools/pkg/pqratchet"
)

func main() {
	if err := run(os.Args[1:]); err != nil {
		fmt.Fprintln(os.Stderr, "pqratchet-vectors:", err)
		os.Exit(1)
	}
}

func run(args []string) error {
	switch {
	case len(args) == 1 && args[0] == "generate":
		return generate()
	case len(args) == 2 && args[0] == "check":
		return check(args[1])
	}
	return errors.New("usage: pqratchet-vectors generate | check FILE")
}

func generate() error {
	f, err := pqratchet.Generate()
	if err != nil {
		return err
	}
	enc := json.NewEncoder(os.Stdout)
	enc.SetIndent("", " ")
	return enc.Encode(f)
}

func check(path string) error {
	in, err := os.Open(path)
	if err != nil {
		return err
	}
	defer in.Close()
	dec := json.NewDecoder(in)
	dec.DisallowUnknownFields()
	var f pqratchet.File
	if err := dec.Decode(&f); err != nil {
		return err
	}
	if err := pqratchet.CheckFile(f); err != nil {
		return err
	}
	fmt.Println("ok:", len(f.Sessions), "sessions")
	return nil
}
