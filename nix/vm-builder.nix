# Single-stage NixOS builder VM for UmbraVOX.
#
# Downloads the dev toolchain closure from cache.nixos.org via a
# host-side network filter (UNIX socket, allowlist-only), then
# builds the full dev VM image natively.
#
# Disks:
#   /dev/vda  — boot disk (this NixOS image, COW overlay)
#   /dev/vdb  — project source with .git (ext2, read-only)
#   /dev/vdc  — scratch disk (qcow2, 100GB, attached with discard=unmap):
#               carries /nix/store, nix's database (/nix/var/nix) and the
#               build directories, so the dependency closure of one build is
#               reused by the next (M40.73/M40.74).  The spent image output is
#               deleted through nix and the freed blocks trimmed before
#               poweroff; the host discards a scratch over its budget.
#
# 9p shares:
#   output    — host directory where the built image is deposited.  It also
#               carries builder-status (exit code) and three one-word control
#               files the seed reads: build-target (flake package to build:
#               vm-image, the default, or qemu-runtime-image), builder-network
#               (proxy or direct, default direct).
#
# Network: QEMU user-mode with restrict=on + guestfwd through
#          host-side allowlist filter (cache.nixos.org:443 only).  Nix has
#          no proxy setting any more; the daemon follows the standard proxy
#          variables, which the builder service derives from builder-network
#          (/run/umbravox/nix-daemon.env, the daemon's EnvironmentFile).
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

    # Builder-specific nix settings beyond the tier defaults.  There is no
    # proxy setting: Nix 2.34 removed `proxy`/`network-proxy` (building this
    # module with one fails: "unknown setting 'proxy'", M40.74) and follows
    # the standard proxy variables instead (measured: a daemon started with
    # https_proxy in its environment reports "Failed to connect to
    # cache.nixos.org port 443 via <proxy>").  Substituter downloads are made
    # by nix-daemon, so the builder service writes those variables to
    # /run/umbravox/nix-daemon.env before it restarts the daemon on the
    # scratch store; the file is absent (direct network) unless the host
    # asks for the proxy through builder-network.
    nix.settings = {
      experimental-features = [ "nix-command" "flakes" ];
      sandbox = true;
    };
    systemd.services.nix-daemon.serviceConfig.EnvironmentFile = [
      "-/run/umbravox/nix-daemon.env"
    ];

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

          # Mount 9p output share
          mkdir -p /output
          mount -t 9p -o trans=virtio,version=9p2000.L output /output 2>/dev/null || {
              echo "[BUILDER] ERROR: Failed to mount 9p output share"
              systemctl poweroff
              exit 1
          }

          # Network mode: "proxy" (the host allowlist proxy through guestfwd;
          # QEMU runs with restrict=on so it is the only way out) or "direct"
          # (UMBRAVOX_BUILDER_UNRESTRICTED, no proxy endpoint exists).  The
          # proxy speaks HTTP CONNECT; TLS is end-to-end, so certificate
          # validation and package signatures are unchanged.
          netmode=direct
          if [ -r /output/builder-network ]; then
              netmode="$(tr -d '[:space:]' < /output/builder-network)"
          fi
          case "$netmode" in
              proxy|direct) ;;
              *)
                  echo "[BUILDER] ERROR: unsupported network mode '$netmode'"
                  printf "1\n" > /output/builder-status
                  systemctl poweroff
                  exit 1
                  ;;
          esac
          mkdir -p /run/umbravox
          envfile=/run/umbravox/nix-daemon.env
          : > "$envfile"
          if [ "$netmode" = proxy ]; then
              for v in HTTPS_PROXY HTTP_PROXY https_proxy http_proxy; do
                  printf '%s=http://10.0.2.100:3128\n' "$v" >> "$envfile"
              done
              printf 'NO_PROXY=localhost,127.0.0.1\nno_proxy=localhost,127.0.0.1\n' >> "$envfile"
          fi
          # This script's own nix invocations (the client) use the same
          # variables as the daemon, which reads the file when it is started
          # below.
          set -a
          . "$envfile"
          set +a
          echo "[BUILDER] Network: $netmode"

          # Mount and format scratch disk
          mkdir -p /nix-scratch
          if ! blkid /dev/vdc >/dev/null 2>&1; then
              echo "[BUILDER] Formatting scratch disk..."
              mkfs.ext4 -q -L nix-scratch /dev/vdc
          fi
          # Online discard: extents the guest frees are unmapped in the host
          # qcow2 (attached with discard=unmap) instead of only being reused
          # after the file has grown.
          mount -o discard /dev/vdc /nix-scratch

          # nix must not hold the store or its database open while they move.
          systemctl stop nix-daemon.socket nix-daemon.service 2>/dev/null || true

          # The scratch store replaces /nix/store for this boot, so every
          # path of the running system has to be on it.  On first use that is
          # the image's whole store; a later seed adds only what the scratch
          # lacks (it keeps the paths of earlier boots).
          mkdir -p /nix-scratch/store
          for p in /nix/store/*; do
              b="$(basename "$p")"
              if [ ! -e "/nix-scratch/store/$b" ]; then
                  cp -a "$p" /nix-scratch/store/ || {
                      echo "[BUILDER] ERROR: could not copy $b to the scratch store"
                      printf "1\n" > /output/builder-status
                      systemctl poweroff
                      exit 1
                  }
              fi
          done
          mount --bind /nix-scratch/store /nix/store

          # The store alone is not a cache.  nix's database decides what is
          # valid, and on the per-boot root filesystem it was empty on every
          # boot: nix re-fetched and re-built everything on top of the files
          # of the previous build (measured 2026-12-05, M40.73).  Seed the
          # scratch with the image's own database on first use and keep it
          # with the store from then on.  A scratch from an older seed keeps
          # its database; nix upgrades the schema in place.
          if [ ! -d /nix-scratch/nix-var ]; then
              echo "[BUILDER] Seeding the scratch store database..."
              mkdir -p /nix-scratch/nix-var
              cp -a /nix/var/nix/. /nix-scratch/nix-var/ 2>/dev/null || true
          fi
          mount --bind /nix-scratch/nix-var /nix/var/nix

          # Redirect /tmp and build temp to scratch disk
          mkdir -p /nix-scratch/tmp
          mount --bind /nix-scratch/tmp /tmp

          # Restart nix-daemon on the scratch store
          systemctl start nix-daemon.socket nix-daemon.service
          sleep 2

          # Which flake package to build is selected by the host through one
          # word in the output share.  Seeds that predate this convention
          # always built vm-image, which is why ./uv refuses the runtime
          # target on them (M40.73).
          target=vm-image
          if [ -r /output/build-target ]; then
              target="$(tr -d '[:space:]' < /output/build-target)"
          fi
          case "$target" in
              # testnet-image: the MVP-09 test network (nix/vm-testnet.nix,
              # 2026-12-16); seeds before this line refuse it.
              vm-image|qemu-runtime-image|testnet-image) ;;
              *)
                  echo "[BUILDER] ERROR: unsupported build target '$target'"
                  printf "1\n" > /output/builder-status
                  systemctl poweroff
                  exit 1
                  ;;
          esac

          # Hand space back before poweroff.  The one thing that is certainly
          # spent is the build result: its image has been exported.  Delete
          # it through nix so the persistent database stays consistent with
          # the store (the output is a leaf, nothing references it); if nix
          # refuses, leave it, the host's scratch budget removes an oversized
          # disk instead.  Dependency closures stay: the next build reuses
          # them.  Then drop the directories of failed builds and trim, so
          # the host qcow2 gets the freed blocks back.
          release_space() {
              if [ -L /nix-scratch/workspace/result ]; then
                  out="$(readlink -f /nix-scratch/workspace/result)"
                  rm -f /nix-scratch/workspace/result
                  if ! nix-store --delete "$out" >/dev/null 2>&1; then
                      echo "[BUILDER] could not delete $out through nix; left in place"
                  fi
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
