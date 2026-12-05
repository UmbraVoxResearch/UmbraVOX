# Minimal NixOS VM image for running the UmbraVOX binary.
#
# Unlike vm-image.nix (full dev toolchain), this image contains only
# the runtime dependencies needed to execute a pre-built umbravox
# binary.  The binary is expected on a secondary disk (/dev/vdb)
# mounted read-only at /app.
#
# Build:
#   nix-build nix/vm-runtime.nix -A qemu
#
{ pkgs ? import <nixpkgs> { system = "x86_64-linux"; } }:

let
  # Shared NixOS module for QEMU runtime images.
  runtimeBase = { config, lib, modulesPath, pkgs, ... }: {
    imports = [ ./tiers/base.nix ];

    # Mount the application disk and exec the umbravox binary.
    systemd.services.umbravox-runtime = {
      description = "UmbraVOX runtime application";
      wantedBy = [ "multi-user.target" ];
      after = [ "local-fs.target" ];
      path = config.environment.systemPackages ++ [ pkgs.mount ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = pkgs.writeShellScript "umbravox-runtime-start" ''
          set -euo pipefail
          export PATH=/run/current-system/sw/bin:/run/current-system/sw/sbin:$PATH

          # Mount the application disk (rw so we can fix permissions)
          mkdir -p /app
          mount -o exec -t ext4 /dev/vdb /app

          # genext2fs preserves the host modes and the host publishes the
          # executables 0755; the disk is normally read-only. This only
          # matters for an image attached read-write with wrong modes.
          chmod +x /app/bin/umbravox 2>/dev/null || true
          chmod +x /app/lib/ld-linux-x86-64.so.2 2>/dev/null || true

          # Provide runtime library path for dynamically-linked deps
          export LD_LIBRARY_PATH=/app/lib

          # The host selects the terminal through one word in the output
          # share: "vga" (tty1, ./uv run gui) or "serial" (ttyS0, ./uv run
          # and ./uv run headless).  Without the share the image behaves as
          # it always did: the VGA console.
          mode=vga
          mkdir -p /output
          if mount -t 9p -o trans=virtio,version=9p2000.L output /output 2>/dev/null; then
              if [ -r /output/run-mode ]; then
                  mode="$(tr -d '[:space:]' < /output/run-mode)"
              fi
          fi
          case "$mode" in
              vga) tty=/dev/tty1 ;;
              serial) tty=/dev/ttyS0 ;;
              *)
                  echo "[RUNTIME] unknown run-mode '$mode'; using the VGA console"
                  tty=/dev/tty1
                  ;;
          esac
          rm -f /output/umbravox-exit-status 2>/dev/null || true

          rc=1
          if [ ! -x /app/bin/umbravox ]; then
              echo "[RUNTIME] /app/bin/umbravox not found"
          elif [ ! -e "$tty" ]; then
              echo "[RUNTIME] $tty does not exist"
          else
              echo "[RUNTIME] Starting /app/bin/umbravox on $tty"
              # A new session with the terminal as its controlling tty gives
              # the application a real /dev/tty; its TUI switches terminal
              # modes through it.
              "${pkgs.util-linux}/bin/setsid" --ctty --wait /app/bin/umbravox <"$tty" >"$tty" 2>&1 || rc=$?
          fi

          # Record exit status for the host to inspect
          echo "$rc" > /run/umbravox-exit-status
          echo "$rc" > /output/umbravox-exit-status 2>/dev/null || true
          exit "$rc"
        '';
        StandardOutput = "journal+console";
        StandardError = "journal+console";
        TimeoutStartSec = "3600";
      };
    };

    # Power off after the runtime service completes (success or failure).
    systemd.services.umbravox-shutdown = {
      description = "Shutdown after umbravox-runtime completes";
      wantedBy = [ "multi-user.target" ];
      after = [ "umbravox-runtime.service" ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = "${pkgs.systemd}/bin/systemctl poweroff";
      };
    };
  };

  # -- QEMU variant -----------------------------------------------------------

  qemuConfig = { config, lib, modulesPath, pkgs, ... }: {
    imports = [ runtimeBase ];

    boot.loader.grub.device = "/dev/vda";
    boot.initrd.availableKernelModules = [
      "virtio_pci" "virtio_blk" "9p" "9pnet" "9pnet_virtio" "ext4"
    ];

    # Kernel messages go to both consoles, the serial line being the primary
    # one (/dev/console), so a headless `./uv run` on the serial console sees
    # the boot and the service output.  Which terminal the application runs
    # on is chosen per run by the host through run-mode in the output share
    # (see umbravox-runtime-start): tty1 for `./uv run gui`, ttyS0 for
    # `./uv run` and `./uv run headless`.
    boot.kernelParams = lib.mkForce [ "console=tty0" "console=ttyS0" "panic=1" ];

    # Auto-login on the VGA console (GUI mode)
    services.getty.autologinUser = lib.mkForce "root";
    systemd.services."getty@tty1".enable = true;
  };

  qemuNixos = import (pkgs.path + "/nixos") {
    system = "x86_64-linux";
    configuration = qemuConfig;
  };

  qemuImage = import ./make-disk-image.nix {
    inherit pkgs;
    lib = pkgs.lib;
    config = qemuNixos.config;
    diskSize = "auto";
    additionalSpace = "512M";
    format = "raw";
    partitionTableType = "legacy";
    copyChannel = false;
  };

in {
  # QEMU: full bootable disk image with GRUB + partition table (for ./uv run gui)
  qemu = qemuImage;
}
