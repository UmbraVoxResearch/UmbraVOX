# NixOS VM disk image for isolated UmbraVOX build/test/release.
#
# Contains the full development toolchain (GHC 9.14.1, cabal, F*, Z3, etc.)
# with zero external dependencies — no network access needed in-guest.
#
# The guest boots, mounts the source tree from /dev/vdb, copies it to a
# writable tmpfs, runs the pipeline, and shuts down.
#
# Build:
#   nix build .#vm-image            (via flake)
#   nix-build nix/vm-image.nix      (standalone)
#
# The output is a raw disk image: result/nixos.raw
# M36A: karamelHome defaults to null for the STANDALONE build path.
# `./uv vm build-image` invokes `nix-build nix/vm-image.nix -A qemu` standalone
# inside the OFFLINE builder VM, whose persistent scratch store is seeded only from
# the builder's baked /nix/store.  KaRaMeL's closure is not in that store, and the
# builder has no network to fetch it, so defaulting karamelHome to a built derivation
# here breaks the whole image build offline.  KaRaMeL is instead supplied explicitly
# via the FLAKE path: flake.nix's mkKaramelHome passes a concrete karamelHome to
# `nix/vm-image.nix` for `nix build .#vm-image`.  Built from the vendored source in
# contrib/karamel (commit 4697965c, matched to our F* 2026.03.24 / OCaml 5.4.1).
# Until the builder's offline store is seeded with KaRaMeL's closure (M36A follow-up),
# the standalone path leaves KRML_HOME unset — the VM boots normally without krml.
{ pkgs ? import <nixpkgs> { system = "x86_64-linux"; }
, karamelHome ? null
}:

let
  # Auto-detect F* cache from the source tree.
  # The two-stage VM build copies .checked files to nix/fstar-cache/
  # before rebuilding the image. If present, they're baked in.
  fstarCacheDir = ../nix/fstar-cache;
  fstarCachePath = if builtins.pathExists fstarCacheDir
    then fstarCacheDir
    else null;

  nixosConfig = { config, lib, modulesPath, pkgs, ... }: {
    imports = [ ./tiers/dev.nix ];
    _module.args.karamelHome = karamelHome;

    boot.loader.grub.device = "/dev/vda";
    boot.initrd.availableKernelModules = [
      "virtio_pci" "virtio_blk" "virtio_scsi" "virtio_net" "ext4"
    ];

    # Auto-run smoke pipeline on boot, then shut down
    systemd.services.umbravox-smoke = {
      description = "UmbraVOX isolated build/test/release smoke";
      wantedBy = [ "multi-user.target" ];
      after = [ "local-fs.target" "umbravox-dev-init.service" ];
      path = config.environment.systemPackages ++ [ pkgs.mount pkgs.util-linux ];
      environment = {
        HOME = "/root";
        CABAL_DIR = "/root/.cabal";
      };
      serviceConfig = {
        Type = "oneshot";
        ExecStart = pkgs.writeShellScript "umbravox-vm-smoke" ''
          set -euo pipefail
          export PATH=/run/current-system/sw/bin:/run/current-system/sw/sbin:$PATH

          # Mount source disk to check for vm-dev mode
          mkdir -p /mnt/src
          mount -o ro /dev/vdb /mnt/src 2>/dev/null || true
          # vm-dev/vm-build/vm-test inject .vm-init.sh; skip smoke in that mode.
          if [ -f /mnt/src/.vm-init.sh ]; then
            echo "[VM-SMOKE] vm-dev mode detected (.vm-init.sh present); skipping smoke pipeline."
            umount /mnt/src 2>/dev/null || true
            exit 0
          fi
          # Delegate to the Go vm-smoke binary (pre-built on the source disk).
          # The binary handles source mounting internally (detects already-mounted).
          if [ -x /mnt/src/tools/bin/vm-smoke ]; then
            exec /mnt/src/tools/bin/vm-smoke run
          else
            echo "[VM-SMOKE] Go binary not found; falling back to shell script"
            exec /run/current-system/sw/bin/bash /mnt/src/scripts/vm-smoke-run.sh
          fi
        '';
        StandardOutput = "journal+console";
        StandardError = "journal+console";
        TimeoutStartSec = "1800";
      };
    };

    # Auto-run .vm-init.sh from source disk if present (vm-dev exec mode)
    systemd.services.umbravox-dev-init = {
      description = "UmbraVOX VM development init";
      wantedBy = [ "multi-user.target" ];
      after = [ "local-fs.target" ];
      before = [ "umbravox-smoke.service" ];
      path = config.environment.systemPackages ++ [ pkgs.mount pkgs.util-linux pkgs.e2fsprogs ];
      environment = {
        HOME = "/root";
        CABAL_DIR = "/root/.cabal";
        TERM = "xterm-256color";
      };
      serviceConfig = {
        Type = "oneshot";
        ExecStart = pkgs.writeShellScript "umbravox-vm-dev-init" ''
          set -euo pipefail
          export PATH=/run/current-system/sw/bin:/run/current-system/sw/sbin:$PATH

          # Mount source disk
          mkdir -p /mnt/src
          mount -o ro /dev/vdb /mnt/src 2>/dev/null || true

          # Run .vm-init.sh if it exists on the source disk
          if [ -f /mnt/src/.vm-init.sh ]; then
            exec /run/current-system/sw/bin/bash /mnt/src/.vm-init.sh
          fi
        '';
        StandardOutput = "journal+console";
        StandardError = "journal+console";
        TimeoutStartSec = "infinity"; # host orchestration owns exec deadlines; interactive sessions are open-ended
      };
    };

    # Shut down after both smoke and dev-init complete (success or failure)
    systemd.services.umbravox-shutdown = {
      description = "Shutdown after smoke and dev-init";
      wantedBy = [ "multi-user.target" ];
      after = [ "umbravox-smoke.service" "umbravox-dev-init.service" ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = "${pkgs.systemd}/bin/systemctl poweroff";
      };
    };

    # Pre-built F* cache baked into image (from two-stage VM build).
    # When fstarCachePath is provided, .checked files are pre-installed;
    # when null, the VM runs F* verification cold (slower but still works).
    environment.etc."umbravox-fstar-cache" = lib.mkIf (fstarCachePath != null) {
      source = fstarCachePath;
    };
  };

  nixos = import (pkgs.path + "/nixos") {
    system = "x86_64-linux";
    configuration = nixosConfig;
  };

  # Uses local make-disk-image.nix which replaces cptofs (LKL, 100MB RAM)
  # with mke2fs -d (native e2fsprogs, no RAM limit). This fixes large
  # image builds that fail with I/O errors inside nested VMs.
  image = import ./make-disk-image.nix {
    inherit pkgs;
    lib = pkgs.lib;
    config = nixos.config;
    diskSize = "auto";
    additionalSpace = "16384M";
    format = "raw";
    partitionTableType = "legacy";
    copyChannel = false;
  };

in {
  # QEMU: full bootable disk image with GRUB + partition table
  qemu = image;
}
