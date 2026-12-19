# SPDX-License-Identifier: Apache-2.0
# Test-network image for the MVP-09 integration tests (doc/recovery/TESTNET.md;
# owner decision 2026-12-16: separate VMs without root on the host, and a DNS
# server image that serves only the test VMs).
#
# One image, two roles, both chosen per VM by the harness
# (`./uv vm testnet <scenario>`, tools/cmd/umbravox-vm/cmd_testnet.go):
#
#   network  the bridges of the test LANs, the NAT routers (network
#            namespaces with nftables masquerade) and the DNS server
#            (dnsmasq, authoritative for umbravox.test only, listening only
#            on the test networks);
#   client   the UmbraVOX client, installed from the package disk (the
#            dist/ package the harness verified; its digest is checked
#            against the build's SHA256SUMS and it is unpacked under
#            /opt/umbravox), on the second virtio console (hvc0), which
#            the harness drives.
#
# The image runs no network service by itself.  At boot one service mounts
# the per-VM configuration disk (/dev/vdb, ext2, read-only), the output share
# (9p tag "output", per VM) and runs /cfg/role.sh, which the harness writes:
# addresses, routes, resolver and what to start all come from the run, so the
# image stays generic.  The VM powers off when the role script ends.
#
# The VMs are joined by QEMU stream sockets on the host (unix sockets under
# build/vm/tmp/testnet/), never by TAP devices or the host network.
#
# Build (inside the builder VM): ./uv vm build-testnet-image
{ pkgs ? import <nixpkgs> { system = "x86_64-linux"; } }:

let
  testnetConfig = { config, lib, modulesPath, pkgs, ... }: {
    imports = [ ./tiers/base.nix ];

    boot.loader.grub.device = "/dev/vda";
    boot.initrd.availableKernelModules = [
      "virtio_pci" "virtio_blk" "virtio_net" "9p" "9pnet" "9pnet_virtio" "ext4"
    ];
    # Bridges, veth pairs, namespaces and NAT are configured by the role script.
    # virtio_console: the client's terminal (/dev/hvc0, the harness's socket
    # through a virtconsole); the ISA UART of ttyS1 moved the client's
    # full-screen redraws at about 9.5 KB/s (MVP-09, 2026-12-19).
    boot.kernelModules = [ "bridge" "veth" "nf_tables" "nft_nat" "nft_masq" "nft_chain_nat" "virtio_console" ];
    # The kernel console is ttyS0 (the harness logs it); ttyS1 has no getty.
    boot.kernelParams = lib.mkForce [ "console=ttyS0" "panic=1" ];
    # No getty on the client's console: systemd-getty-generator starts
    # serial-getty@hvc0 for the virtio console, and its agetty/login took
    # the tty from the client about a second after the client started on
    # it (the client died of SIGHUP, exit 129, both clients of the manual
    # run of 2026-12-19). The role script stops the unit too.
    systemd.services."serial-getty@hvc0".enable = false;
    # No time synchronisation: timesyncd resolved the four NTP pool names
    # of the default configuration through the test DNS server (40 queries
    # in the first 30 seconds of a client, 2026-12-19), which the
    # first-launch step of AT-16 counts as the client's egress. The VMs
    # take the host's clock.
    services.timesyncd.enable = false;

    networking.hostName = "umbravox-testnet";
    # Every address, route and filter comes from the role script; the test
    # networks are virtual and reach nothing outside the run.
    networking.useDHCP = false;
    networking.firewall.enable = lib.mkForce false;
    networking.resolvconf.enable = false;

    environment.systemPackages = with pkgs; [
      iproute2
      nftables
      dnsmasq
      ldns          # drill: DNS checks of the network smoke scenario
      iputils
      procps
      gnugrep
      gnused
      findutils
      # The client role installs the dist/ package from the package disk
      # with the documented command (packaging/linux-x86_64/INSTALL.txt:
      # sha256sum, tar -xzf), after checking the archive's digest against
      # the build's SHA256SUMS (MVP-09, B10).
      gnutar
      gzip
    ];

    systemd.services.umbravox-testnet-role = {
      description = "UmbraVOX test-network role (from the configuration disk)";
      wantedBy = [ "multi-user.target" ];
      after = [ "local-fs.target" ];
      path = config.environment.systemPackages ++ [ pkgs.mount pkgs.util-linux pkgs.coreutils pkgs.bash ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = pkgs.writeShellScript "umbravox-testnet-role" ''
          set -u
          export PATH=/run/current-system/sw/bin:/run/current-system/sw/sbin:$PATH
          mkdir -p /cfg /output
          if ! mount -t 9p -o trans=virtio,version=9p2000.L output /output; then
              echo "TESTNET_ROLE=FAIL (no output share)"
              exit 1
          fi
          if ! mount -o ro -t ext2 /dev/vdb /cfg; then
              echo "TESTNET_ROLE=FAIL (no configuration disk)" | tee /output/role-result
              exit 1
          fi
          if [ ! -r /cfg/role.sh ]; then
              echo "TESTNET_ROLE=FAIL (no role script)" | tee /output/role-result
              exit 1
          fi
          echo "TESTNET_ROLE=START $(cat /cfg/name 2>/dev/null)"
          rc=0
          bash /cfg/role.sh > /output/role.log 2>&1 || rc=$?
          echo "$rc" > /output/role-exit
          echo "TESTNET_ROLE=DONE rc=$rc"
          sync
          exit 0
        '';
        StandardOutput = "journal+console";
        StandardError = "journal+console";
        TimeoutStartSec = "infinity";
      };
    };

    systemd.services.umbravox-testnet-shutdown = {
      description = "Power off after the test-network role";
      wantedBy = [ "multi-user.target" ];
      after = [ "umbravox-testnet-role.service" ];
      serviceConfig = {
        Type = "oneshot";
        ExecStart = "${pkgs.systemd}/bin/systemctl poweroff";
      };
    };
  };

  nixos = import (pkgs.path + "/nixos") {
    system = "x86_64-linux";
    configuration = testnetConfig;
  };

  image = import ./make-disk-image.nix {
    inherit pkgs;
    lib = pkgs.lib;
    config = nixos.config;
    diskSize = "auto";
    additionalSpace = "256M";
    format = "raw";
    partitionTableType = "legacy";
    copyChannel = false;
  };

in {
  qemu = image;
}
