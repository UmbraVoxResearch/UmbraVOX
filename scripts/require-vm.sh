#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Sourced by the scripts that run nix, cabal or ghc.  The host nix store is
# never touched (AGENTS.md), so they run only in an UmbraVOX VM: NixOS with
# the host name the nix/ modules give every guest (umbravox-*).

require_vm() {
    local name=""
    if [[ -e /etc/NIXOS ]]; then
        read -r name < /proc/sys/kernel/hostname || true
    fi
    case "$name" in
        umbravox-*) return 0 ;;
    esac
    echo "$1 is not run on the host: the host nix store is never touched (AGENTS.md)." >&2
    echo "It runs nix, cabal or ghc; run it inside an UmbraVOX VM (./uv dev)." >&2
    exit 1
}
