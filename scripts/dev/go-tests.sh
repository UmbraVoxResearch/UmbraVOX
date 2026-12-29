#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# On the host: format, vet and tests of the Go tools. No ./uv command runs them. Caches stay in build/go/.
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 2
root=$PWD; mkdir -p build/go/tmp
export GOTOOLCHAIN=local GOPROXY=off GOSUMDB=off GOWORK=off GOFLAGS='' \
  GOMODCACHE=$root/build/go/mod GOCACHE=$root/build/go/cache GOTMPDIR=$root/build/go/tmp
cd tools || exit 2
bad=$(gofmt -l cmd pkg); [ -z "$bad" ] || { echo "gofmt: $bad"; exit 1; }
go vet ./... && go test ./...
