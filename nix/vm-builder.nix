# Single-stage NixOS builder VM for UmbraVOX.
#
# Downloads the dev toolchain closure from cache.nixos.org via a
# host-side network filter (UNIX socket, allowlist-only), then
# builds the full dev VM image natively.
#
# Disks:
#   /dev/vda  — boot disk (this NixOS image, COW overlay)
#   /dev/vdb  — project source with .git (ext2, read-only)
#   /dev/vdc  — scratch disk (qcow2, 100GB, attached with discard=unmap) for
#               /nix/store overlay + build.  Its files persist across builds,
#               but nix's database lives on the per-boot overlay, so nothing
#               is reused until /nix/var/nix is persisted too (open, M40.73)
#
# 9p shares:
#   output    — host directory where the built image is deposited.  It also
#               carries builder-status (exit code) and, optionally,
#               build-target: one flake package name (vm-image, the default,
#               or qemu-runtime-image) selecting what to build.
#
# Network: QEMU user-mode with restrict=on + guestfwd through
#          host-side allowlist filter (cache.nixos.org:443 only)
#
# nixpkgs is pinned from flake.lock (not the ambient `<nixpkgs>` channel) so the
# builder image is realised from the SAME nixpkgs rev that flake.lock pins for
# `.#vm-image`.  This matters because the builder evaluates `.#vm-image` offline
# (see ExecStart): it cannot fetch the locked nixpkgs source from github, so we
# seed it by building the builder from that exact rev (its source store path then
# gets copied into the builder store) and override the `.#vm-image` nixpkgs input
# to that local path.  Falls back to the ambient channel only if flake.lock is
# absent (e.g. ad-hoc `nix-build nix/vm-builder.nix` outside a checkout).
{ pkgs ? let
    lock    = builtins.fromJSON (builtins.readFile ../flake.lock);
    nixpkgs = fetchTarball {
      url    = "https://github.com/NixOS/nixpkgs/archive/${lock.nodes.nixpkgs.locked.rev}.tar.gz";
      sha256 = lock.nodes.nixpkgs.locked.narHash;
    };
  in import nixpkgs { system = "x86_64-linux"; }
}:

let
  builderConfig = { config, lib, modulesPath, pkgs, ... }: {
    imports = [ ./tiers/builder.nix ];

    boot.loader.grub.device = "/dev/vda";
    boot.loader.timeout = 0;
    boot.initrd.availableKernelModules = [
      "virtio_pci" "virtio_blk" "virtio_scsi" "virtio_net"
      "9p" "9pnet" "9pnet_virtio" "ext4"
    ];

    networking.hostName = "umbravox-builder";

    # Builder-specific nix settings beyond the tier defaults
    nix.settings = {
      experimental-features = [ "nix-command" "flakes" ];
      sandbox = true;
      # Route daemon-side fetches through the host-side allowlist proxy.
      # The proxy speaks HTTP CONNECT; TLS is end-to-end, so certificate
      # validation and package signatures are unchanged.
      proxy = "http://10.0.2.100:3128";
    };

    environment.systemPackages = with pkgs; [
      findutils
      gnugrep
      gnused
      gnutar
      gzip
      zstd
      which
      gnumake
      e2fsprogs
      mount
      util-linux # fstrim, to hand freed scratch blocks back to the qcow2
    ];

    # Builder service: mount disks, download + build, extract, shut down
    systemd.services.umbravox-builder = {
      description = "UmbraVOX VM image builder";
      wantedBy = [ "multi-user.target" ];
      after = [ "local-fs.target" "nix-daemon.service" "network-online.target" ];
      wants = [ "network-online.target" "nix-daemon.service" ];
      path = config.environment.systemPackages ++ [ pkgs.nix ];
      environment = {
        HOME = "/root";
        NIX_PATH = "nixpkgs=${pkgs.path}";
        HTTPS_PROXY = "http://10.0.2.100:3128";
        HTTP_PROXY = "http://10.0.2.100:3128";
        https_proxy = "http://10.0.2.100:3128";
        http_proxy = "http://10.0.2.100:3128";
        NO_PROXY = "localhost,127.0.0.1";
        no_proxy = "localhost,127.0.0.1";
      };
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        Restart = "no";
        ExecStart = pkgs.writeShellScript "umbravox-builder-run" ''
          set -euo pipefail
          export PATH="/run/current-system/sw/bin:/run/current-system/sw/sbin:$PATH"

          echo "[BUILDER] Starting VM image build..."

          # Mount source disk (project tree with .git)
          mkdir -p /mnt/src
          mount -o ro /dev/vdb /mnt/src || {
              echo "[BUILDER] ERROR: /dev/vdb not found (source disk missing)"
              systemctl poweroff; exit 1
          }

          # Mount and format scratch disk
          mkdir -p /nix-scratch
          if ! blkid /dev/vdc >/dev/null 2>&1; then
              echo "[BUILDER] Formatting scratch disk..."
              mkfs.ext4 -q -L nix-scratch /dev/vdc
          fi
          # Online discard: extents the guest frees are unmapped in the host
          # qcow2 instead of only being reused after the file has grown.
          mount -o discard /dev/vdc /nix-scratch

          # Overlay /nix/store onto scratch disk
          mkdir -p /nix-scratch/store
          cp -a /nix/store/. /nix-scratch/store/ 2>/dev/null || true
          mount --bind /nix-scratch/store /nix/store

          # Redirect /tmp and build temp to scratch disk
          mkdir -p /nix-scratch/tmp
          mount --bind /nix-scratch/tmp /tmp

          # Restart nix-daemon to see new mounts
          systemctl stop nix-daemon.socket nix-daemon.service 2>/dev/null || true
          sleep 1
          systemctl start nix-daemon.socket nix-daemon.service
          sleep 2

          # Mount 9p output share
          mkdir -p /output
          mount -t 9p -o trans=virtio,version=9p2000.L output /output 2>/dev/null || {
              echo "[BUILDER] ERROR: Failed to mount 9p output share"
              printf "1\n" > /tmp/builder-status
              systemctl poweroff
              exit 1
          }

          # Which flake package to build is selected by the host through one
          # word in the output share.  Seeds that predate this convention
          # always built vm-image, which is why ./uv refuses the runtime
          # target on them (M40.73).
          target=vm-image
          if [ -r /output/build-target ]; then
              target="$(tr -d '[:space:]' < /output/build-target)"
          fi
          case "$target" in
              vm-image|qemu-runtime-image) ;;
              *)
                  echo "[BUILDER] ERROR: unsupported build target '$target'"
                  printf "1\n" > /output/builder-status
                  systemctl poweroff
                  exit 1
                  ;;
          esac

          # Hand space back before poweroff.  The scratch store carries no
          # persistent nix database (nix's db lives on the per-boot overlay),
          # so garbage collection has nothing to work from.  Delete the one
          # thing that is certainly spent, the build result (its image has
          # been exported), and the directories of failed builds, then trim
          # so the host qcow2 gets the blocks back.  Dependency closures
          # stay on the disk, but with the per-boot database the next build
          # does not reuse them (measured 2026-12-05); the host therefore
          # removes a scratch disk that exceeds its budget.
          release_space() {
              if [ -L /nix-scratch/workspace/result ]; then
                  rm -rf "$(readlink -f /nix-scratch/workspace/result)" 2>/dev/null || true
                  rm -f /nix-scratch/workspace/result
              fi
              rm -rf /nix-scratch/tmp/* 2>/dev/null || true
              fstrim -v /nix-scratch 2>/dev/null || echo "[BUILDER] fstrim unavailable"
          }

          # Copy source to writable workspace
          mkdir -p /nix-scratch/workspace
          cp -a /mnt/src/. /nix-scratch/workspace/
          cd /nix-scratch/workspace

          # Configure git safe directory
          git config --global --add safe.directory /nix-scratch/workspace

          echo "[BUILDER] Running nix build .#$target ..."
          export TMPDIR=/nix-scratch/tmp
          set +e
          # The flake lock pins nixpkgs; the host-side allowlist proxy
          # permits github.com and cache.nixos.org so the locked source and
          # binary closure can be fetched.  Nix verifies the locked rev and
          # narHash, and package signatures are checked as usual.
          nix build \
              --option build-dir /nix-scratch/tmp \
              --option sandbox-build-dir /build \
              -L ".#$target" \
              -o /nix-scratch/workspace/result 2>&1
          BUILD_STATUS=$?
          set -e

          if [ "$BUILD_STATUS" -ne 0 ]; then
              echo "[BUILDER] ERROR: nix build failed with exit $BUILD_STATUS"
              printf "%s\n" "$BUILD_STATUS" > /output/builder-status
              release_space
              sync
              systemctl poweroff
              exit 1
          fi

          echo "[BUILDER] Build succeeded. Compressing and copying image..."
          if [ -L /nix-scratch/workspace/result ] && [ -e /nix-scratch/workspace/result/nixos.img ]; then
              zstd -T0 -3 /nix-scratch/workspace/result/nixos.img -o /output/nixos.img.zst 2>&1
              echo "[BUILDER] Image compressed and copied successfully."
              printf "0\n" > /output/builder-status
          else
              echo "[BUILDER] ERROR: Expected result/nixos.img not found"
              ls -la /nix-scratch/workspace/result/ 2>/dev/null || true
              printf "1\n" > /output/builder-status
          fi

          release_space
          sync
          echo "[BUILDER] Done. Shutting down."
          systemctl poweroff
        '';
        StandardOutput = "journal+console";
        StandardError = "journal+console";
        TimeoutStartSec = "7200";
      };
    };
  };

  nixos = import (pkgs.path + "/nixos") {
    system = "x86_64-linux";
    configuration = builderConfig;
  };

  image = import ./make-disk-image.nix {
    inherit pkgs;
    lib = pkgs.lib;
    config = nixos.config;
    diskSize = "auto";
    additionalSpace = "1024M";
    format = "raw";
    partitionTableType = "legacy";
    copyChannel = false;
  };

in image
