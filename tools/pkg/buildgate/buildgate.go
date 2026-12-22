// SPDX-License-Identifier: Apache-2.0

// Package buildgate is the one gated Haskell build step of ./uv: a cabal
// build whose full output is kept on the output share and that fails on any
// GHC warning in the modules it compiled (zero-warning rule, M40.71b).
//
// Every ./uv command that compiles Haskell runs this step before anything
// else of it compiles (cabal test and cabal run included: a build prints
// only the modules it recompiled, so a compile outside the step would never
// be seen by it).  The step is step.sh, run in the guest from the project
// root; the guest scripts (scripts/test-shards.sh, scripts/dev/) call the
// same file, and scripts/dev/warning-gate-control.sh is its fault control
// (./uv check warning-gate).
package buildgate

import "strings"

// GuestPath is the step inside the guest's project root.
const GuestPath = "tools/pkg/buildgate/step.sh"

// Log is the development build's full log in the guest
// (build/vm-output/cabal-build.log on the host): ./uv build, ./uv test,
// ./uv verify and ./uv check all write it.
const Log = "/output/cabal-build.log"

// CodegenLog is the log of the gated build of the codegen executable that
// ./uv build runs before `cabal run codegen`.
const CodegenLog = "/output/cabal-build-codegen.log"

// Step renders the guest command that runs the step with the given cabal
// build arguments, verbatim: log is a path in the guest and every argument
// is one shell word whatever it contains.
func Step(log string, cabalArgs ...string) string {
	words := make([]string, 0, len(cabalArgs)+3)
	words = append(words, "bash", GuestPath, quote(log))
	for _, a := range cabalArgs {
		words = append(words, quote(a))
	}
	return strings.Join(words, " ")
}

// All is the gated build of every component with the tests enabled, which is
// what ./uv build, ./uv test, ./uv verify and ./uv check run; the extra cabal
// arguments follow (a --builddir, a constraint).
func All(log string, extra ...string) string {
	return Step(log, append([]string{"all", "--enable-tests"}, extra...)...)
}

// Component is the gated build of one component target (for example
// "codegen") before a cabal run of it.
func Component(log, target string) string {
	return Step(log, target, "--enable-tests")
}

// quote writes one shell word: single quotes, and a single quote of the word
// itself as '"'"' (close, a quoted quote, reopen).
func quote(s string) string {
	return "'" + strings.ReplaceAll(s, "'", `'"'"'`) + "'"
}
