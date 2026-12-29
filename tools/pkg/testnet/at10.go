// SPDX-License-Identifier: Apache-2.0

package testnet

// The installed-package AT-10 probe's control scripts (the MVP-09 register,
// "AT-10 strict installed profile"; run by `./uv vm testnet at-10`,
// tools/cmd/umbravox-vm/cmd_testnet_at10.go) on the package a client VM
// installed from dist/: the strict profile, the exact archive bytes. They
// repeat on the installed bytes what the register measured on the built
// strict executables on 2026-12-15: the CLI surface (the tooling
// subcommands and unknown commands refused, exit 64), the headless node's
// refusals, the core-file policy and the non-dumpable process (out of
// process, as nobody, with a dumpable control), the disk writes of a first
// launch (with a control file the audit must see), and the launcher's
// behaviour on the installed package (owner decision REV-D4, with its own
// control). Every script is run through the control channel by the
// harness as a recorded step: a script that does not run, or exits non-zero,
// is a failed step, never a pass.

import (
	"strconv"
	"strings"
)

// ToolingCommands are the development and release tooling subcommands the
// client's CLI dispatches (src/UmbraVox/Tools/ReleaseBridge.hs,
// bridgeCommandNames). The strict profile refuses each with exit 64 before
// any process starts (AT-10). TestAT10ToolingCommandsMatchSource keeps this
// list equal to the source's.
var ToolingCommands = []string{
	"build", "test", "verify", "release-lane-readiness", "release-lane-readiness-bridge",
	"vm-smoke", "vm-image-clean", "vm-image-build", "firecracker-smoke", "firecracker-image-build",
	"release-sbom-generate", "release-license-bundle-generate", "release-license-check",
	"release-linking", "release-manifest", "release-checksums", "smoke-linux", "smoke-appimage",
	"lane-qemu", "lane-firecracker", "gate-assurance", "vm-integration-test", "verify-traffic",
	"vm-forensics", "fstar-report",
}

// AT10Dir is the probe's scratch in the guest (/run is a tmpfs: the
// probe's own files stay outside the audit of the VM's filesystems).
const AT10Dir = "/run/at10"

// AT10Passphrase is the passphrase of the probe's store: eight uncommon
// words (the passphrase policy REV-D2 estimates 88 bits).
const AT10Passphrase = "violet lantern harvest meadow copper autumn whisper garden"

// AT10Data is the data directory of the probe's node (its HOME's .umbravox:
// the headless node reads DATA/config from there), owned by nobody.
const AT10Data = "/work/at10/home/.umbravox"

func AT10ToolingScript(P string) string {
	var b strings.Builder
	b.WriteString("mkdir -p " + AT10Dir + "\nP=" + P + "\nbad=''\nn=0\n")
	b.WriteString("for c in")
	for _, c := range ToolingCommands {
		b.WriteString(" " + ShellQuote(c))
	}
	b.WriteString(`; do
  "$P/bin/umbravox" "$c" >` + AT10Dir + `/out 2>&1; rc=$?
  if [ "$rc" -eq 64 ] && grep -q 'strict MVP' ` + AT10Dir + `/out; then n=$((n+1)); else bad="$bad [$c rc=$rc]"; fi
done
# release-bridge build (a tooling command through the bridge), release-bridge
# alone and an unknown command: exit 64 with the strict profile's message.
for a in 'release-bridge build' release-bridge no-such-command; do
  "$P/bin/umbravox" $a >` + AT10Dir + `/out 2>&1; rc=$?
  if [ "$rc" -eq 64 ] && grep -q 'strict MVP' ` + AT10Dir + `/out; then n=$((n+1)); else bad="$bad [$a rc=$rc]"; fi
done
# Positive controls: the installed client is not refusing everything.
"$P/bin/umbravox" --help >` + AT10Dir + `/out 2>&1 && grep -q 'usage: umbravox' ` + AT10Dir + `/out || bad="$bad [--help rc=$?]"
"$P/bin/umbravox" --version >` + AT10Dir + `/out 2>&1 && grep -q 'profile=strict' ` + AT10Dir + `/out || bad="$bad [--version rc=$?]"
rm -f ` + AT10Dir + `/out
[ -z "$bad" ] || { echo "not as required:$bad"; exit 1; }
echo "refused $n of ` + strconv.Itoa(len(ToolingCommands)+3) + ` commands with exit 64 (` + strconv.Itoa(len(ToolingCommands)) + ` tooling subcommands, release-bridge build, release-bridge, an unknown command); --help and --version run"
`)
	return b.String()
}

func AT10HeadlessScript(P string) string {
	return "mkdir -p " + AT10Dir + "\n" + `H=` + P + `/bin/umbravox-headless
bad=''
refuse() {
  "$H" "$@" >` + AT10Dir + `/out 2>&1; rc=$?
  if [ "$rc" -eq 64 ] && grep -q 'umbravox-headless' ` + AT10Dir + `/out; then :; else bad="$bad [$* rc=$rc]"; fi
}
refuse --no-such-option
refuse --scenario bogus
refuse --peers 10.77.1.10:7853
refuse --port 70000
refuse --port
refuse --timeout x
refuse extra-argument
"$H" --help >` + AT10Dir + `/out 2>&1; rc=$?
[ "$rc" -eq 0 ] && grep -q 'usage: umbravox-headless' ` + AT10Dir + `/out || bad="$bad [--help rc=$rc]"
rm -f ` + AT10Dir + `/out
[ -z "$bad" ] || { echo "not as required:$bad"; exit 1; }
echo "headless: 7 refusals with exit 64 and the usage; --help exit 0"
`
}

// AT10StartScript writes the node's data directory (owned by nobody: the
// node runs as nobody, so a dumpable process would be readable by another
// nobody process), the marker of the disk-write audit, and starts the
// strict headless node in the background for 60 s. The node is found by
// its executable (the package's bundled loader) and its command line,
// and its pid written to the scratch; the other scripts read it.
func AT10StartScript(P string) string {
	return "mkdir -p " + AT10Dir + "\n" + `H=` + P + `/bin/umbravox-headless
D=` + AT10Data + `
rm -rf /work/at10
mkdir -p "$D"
printf 'passphrase_file = %s/pw\n' "$D" > "$D/config"
printf '%s\n' '` + AT10Passphrase + `' > "$D/pw"
chmod 600 "$D/config" "$D/pw"
chown -R 65534:65534 /work/at10/home
# nobody must reach its home through /work: the image mounts /work as a
# tmpfs with mode 0700 (nix/vm-base.nix), and in run 4 of 2026-12-19
# nobody could not read the configuration through it (the node found no
# passphrase and failed closed). Only the mode changes, no content (the
# audit reads mtimes).
echo "/work before: $(stat -c '%a %U' /work)"
chmod 755 /work /work/at10 /work/at10/home
echo "passwd entry of uid 65534: $(grep ':65534:' /etc/passwd)"
echo "the environment of a nobody process: $(env -i HOME=/work/at10/home PATH=/run/current-system/sw/bin setpriv --reuid=65534 --regid=65534 --clear-groups /run/current-system/sw/bin/env | tr '\n' ' ')"
# The precondition of the node's configuration, checked as nobody: the
# passphrase file is read by the node, not by this script.
got=$(setpriv --reuid=65534 --regid=65534 --clear-groups cat "$D/config" 2>&1) || { echo "nobody cannot read $D/config: $got"; exit 1; }
[ "$got" = "passphrase_file = $D/pw" ] || { echo "the configuration is not what this script wrote: $got"; exit 1; }
setpriv --reuid=65534 --regid=65534 --clear-groups cat "$D/pw" > /dev/null 2>&1 || { echo "nobody cannot read the passphrase file"; exit 1; }
echo "nobody reads its configuration and passphrase file ($D)"
sleep 1
touch ` + AT10Dir + `/marker
( setsid nohup env -i HOME=/work/at10/home PATH=/run/current-system/sw/bin \
    setpriv --reuid=65534 --regid=65534 --clear-groups \
    "$H" --timeout 60 --port 7854 > ` + AT10Dir + `/node.log 2>&1 < /dev/null; echo $? > ` + AT10Dir + `/node-exit ) &
# The node's output is block-buffered in its file (run 5 of 2026-12-19:
# "listening" appeared there only at its exit), so the listener is read
# from the kernel's tables: port 7854 in state LISTEN (0A).
listen() { cat /proc/net/tcp /proc/net/tcp6 2>/dev/null | awk '$4 == "0A" && $2 ~ /:'"$(printf '%04X' 7854)"'$/' | grep -q .; }
for i in $(seq 1 60); do
  for p in /proc/[0-9]*; do
    # The node: the bundled loader of the installed package running its
    # headless program. Not by owner: a non-dumpable process's /proc/<pid>
    # is root's (the dumpability check below relies on it), and not by a
    # pattern alone: the searching grep carries the pattern in its own
    # command line.
    [ "$(readlink "$p/exe" 2>/dev/null)" = '` + P + `/lib/ld-linux-x86-64.so.2' ] || continue
    if tr '\0' '\n' < "$p/cmdline" 2>/dev/null | grep -qx '` + P + `/libexec/umbravox-headless'; then echo "${p#/proc/}" > ` + AT10Dir + `/pid; fi
  done
  [ -s ` + AT10Dir + `/pid ] && listen && break
  sleep 0.5
done
[ -s ` + AT10Dir + `/pid ] || { echo "the strict headless node did not start:"; cat ` + AT10Dir + `/node.log; exit 1; }
listen || { echo "the node does not listen on 7854:"; cat ` + AT10Dir + `/node.log; exit 1; }
pid=$(cat ` + AT10Dir + `/pid)
[ -d /proc/$pid ] || { echo "the node ended during its start check:"; cat ` + AT10Dir + `/node.log; exit 1; }
echo "strict headless node pid $pid, real uid $(awk '/^Uid:/{print $2}' /proc/$pid/status), /proc/$pid is $(stat -c %U /proc/$pid)'s, exe $(readlink /proc/$pid/exe)"
`
}

func AT10LimitsScript() string {
	return "mkdir -p " + AT10Dir + "\n" + `pid=$(cat ` + AT10Dir + `/pid)
[ -n "$pid" ] && [ -d /proc/$pid ] || { echo "the node (pid $pid) ended before the limit check"; exit 1; }
lim=$(sed -n 's/^Max core file size *//p' /proc/$pid/limits | awk '{print $1, $2}')
[ "$lim" = "0 0" ] || { echo "core file size limits of the node: $lim (want 0 0)"; exit 1; }
echo "core file size limits of pid $pid: soft 0, hard 0"
`
}

func AT10DumpableScript() string {
	return "mkdir -p " + AT10Dir + "\n" + `pid=$(cat ` + AT10Dir + `/pid)
[ -n "$pid" ] && [ -d /proc/$pid ] || { echo "the node (pid $pid) ended before the dumpability check"; exit 1; }
bad=''
owner=$(stat -c %U /proc/$pid/mem)
[ "$owner" = root ] || bad="$bad [/proc/$pid/mem is $owner's]"
if setpriv --reuid=65534 --regid=65534 --clear-groups cat /proc/$pid/environ > ` + AT10Dir + `/env 2> ` + AT10Dir + `/env.err; then
  bad="$bad [a nobody process read the node's environment]"
fi
# Control: a plain process of nobody is dumpable.
setpriv --reuid=65534 --regid=65534 --clear-groups sleep 30 &
cp=$!
sleep 0.5
cowner=$(stat -c %U /proc/$cp/mem)
[ "$cowner" = nobody ] || bad="$bad [control: /proc/$cp/mem is ${cowner}'s]"
setpriv --reuid=65534 --regid=65534 --clear-groups cat /proc/$cp/environ > /dev/null 2> ` + AT10Dir + `/cenv.err || bad="$bad [control: the environment of a plain nobody process is unreadable]"
kill $cp 2>/dev/null
echo "node: /proc/$pid/mem is $owner's; its environment to nobody: $(head -c 100 ` + AT10Dir + `/env.err | tr '\n' ' '); control sleep: /proc/$cp/mem is ${cowner}'s, its environment readable"
[ -z "$bad" ] || { echo "not as required:$bad"; exit 1; }
echo "the strict node is not dumpable; the control process is"
`
}

// AT10AuditScript lists what changed since the marker on every filesystem
// of the VM except the kernel's pseudo-filesystems (/proc, /sys, /dev,
// /run: memory, where the probe keeps its scratch) and the 9p shares, to
// which the probe itself writes. /work, the filesystem of the node's data
// directory, is a tmpfs of its own (nix/vm-base.nix), which `find /
// -xdev` does not enter: in run 7 of 2026-12-19 the audit of the root
// filesystem alone listed nothing of DATA. Within each filesystem -xdev
// holds; /nix and the system journal, which the VM's own services write,
// are excluded and the journal counted; the VM's own session accounting
// (wtmp, lastlog2) is excluded by exact name and shown, as the journal
// is. The list must be exactly DATA, its identity store, the two empty lock
// files (App/InstanceLock) and the directory
// of the control (/var/tmp, whose entry the control's file changes). The
// marker is in the probe's scratch (/run: tmpfs, not audited), so no
// directory of an audited filesystem changes with it. Control: a file the
// script writes under /var/tmp must be listed.
func AT10AuditScript() string {
	return "mkdir -p " + AT10Dir + "\n" + `pid=$(cat ` + AT10Dir + `/pid)
[ -n "$pid" ] && [ -d /proc/$pid ] || { echo "the node (pid $pid) ended before the audit"; cat ` + AT10Dir + `/node.log; exit 1; }
D=` + AT10Data + `
[ -s "$D/identity.store" ] || { echo "no identity store:"; ls -la "$D"; exit 1; }
# The VM's own session accounting (wtmp, btmp, lastlog2, wtmpdb: written
# by its boot and services, as the journal is; run 6 of 2026-12-19: a
# record landed two seconds after the marker) is excluded by exact name
# and shown: none of these files is writable by nobody.
# Every mount of the VM is audited but the kernel's pseudo-filesystems
# (/proc, /sys, /dev, /run) and the 9p shares (the probe writes to
# /output itself). /work is a tmpfs of its own (nix/vm-base.nix): find /
# -xdev does not enter it (run 7 of 2026-12-19: the audit listed nothing
# of DATA). A mount of a type this script does not know is audited, never
# skipped; the audited set is printed and must hold /work.
audited() { findmnt -rno TARGET,FSTYPE | awk '$2 != "9p" && $1 !~ /^\/(proc|sys|dev|run)(\/|$)/ { print $1 }'; }
mounts=$(audited)
echo "$mounts" | grep -qx /work || { echo "the audit does not cover /work: $(findmnt -rno TARGET,FSTYPE | tr '\n' ' ')"; exit 1; }
echo "filesystems audited (every mount but /proc, /sys, /dev, /run and the 9p shares): $(findmnt -rno TARGET,FSTYPE | awk '$2 != "9p" && $1 !~ /^\/(proc|sys|dev|run)(\/|$)/ { print $1 " (" $2 ")" }' | tr '\n' ' ')"
echo "marker: $(stat -c '%y' ` + AT10Dir + `/marker); identity store: $(stat -c '%y' "$D/identity.store")"
audit() { find $mounts -xdev -newer ` + AT10Dir + `/marker 2>/dev/null | grep -v '^/nix/' | grep -v '^/var/log/journal/' | grep -v -x -e /var/log/wtmp -e /var/log/btmp -e /var/lib/lastlog -e /var/lib/lastlog/lastlog2.db -e /var/lib/wtmpdb -e /var/lib/wtmpdb/wtmp.db | sort -u; }
echo "session records of the VM (wtmp): $(last -n 3 -F 2>/dev/null | tr -s ' ' | tr '\n' '|')"
echo "lastlog2 records: $(lastlog2 2>/dev/null | tail -n 2 | tr -s ' ' | tr '\n' '|')"
touch /var/tmp/at10-control
sleep 1
audit | grep -qx /var/tmp/at10-control || { rm -f /var/tmp/at10-control; echo "the audit does not see the file written under /var/tmp (control failed)"; exit 1; }
rm -f /var/tmp/at10-control
changed=$(audit)
printf '%s\n' "$D" "$D/identity.store" "$D/lock" "$D/identity.store.lock" /var/tmp > ` + AT10Dir + `/expected
extra=$(echo "$changed" | grep -v -x -F -f ` + AT10Dir + `/expected)
[ -z "$extra" ] || { echo "written outside DATA since the marker:"; echo "$extra"; exit 1; }
echo "$changed" | grep -qx "$D/identity.store" || { echo "the audit does not list the identity store:"; echo "$changed"; exit 1; }
journal=$(find /var/log/journal -newer ` + AT10Dir + `/marker -type f 2>/dev/null | wc -l)
echo "changed since the marker on the audited filesystems (outside /nix and the journal): $(echo "$changed" | tr '\n' ' '); journal files written by the VM's own services: $journal"
`
}

func AT10EndScript() string {
	return "mkdir -p " + AT10Dir + "\n" + `for i in $(seq 1 150); do [ -e ` + AT10Dir + `/node-exit ] && break; sleep 1; done
[ -e ` + AT10Dir + `/node-exit ] || { echo "the node did not end within its timeout"; exit 1; }
rc=$(cat ` + AT10Dir + `/node-exit)
cp ` + AT10Dir + `/node.log /output/at10-node.log
[ "$rc" = 0 ] || { echo "the node ended with status $rc:"; cat ` + AT10Dir + `/node.log; exit 1; }
[ -e ` + AT10Data + `/umbravox.log ] && { echo "runtime logging wrote DATA/umbravox.log with debug_log off"; exit 1; }
echo "node exit 0 after its timeout; no DATA/umbravox.log (debug_log off by default); $(wc -l < ` + AT10Dir + `/node.log) output lines; the identity store is $(stat -c '%a %U' ` + AT10Data + `/identity.store)"
tail -n 3 ` + AT10Dir + `/node.log
`
}

// AT10LauncherScript: REV-D4 on the installed package. Through a
// symbolic link, with LD_* variables set, the launcher reports the
// installed version and the bundled loader receives none of them (no
// LD_DEBUG line names the package); control: the bundled loader run
// directly with LD_DEBUG=libs names the package.
func AT10LauncherScript(P string) string {
	return "mkdir -p " + AT10Dir + "\n" + `bad=''
mkdir -p /root/bin
ln -sfn '` + P + `/bin/umbravox' /root/bin/umbravox
want=$(cat /output/installed-version.txt)
got=$(env -i HOME=/root PATH=/run/current-system/sw/bin LD_PRELOAD=/nonexistent/inert.so LD_LIBRARY_PATH=/nonexistent LD_AUDIT=/nonexistent/audit.so LD_DEBUG=libs /root/bin/umbravox --version 2> ` + AT10Dir + `/ld.err | head -n 1)
[ "$got" = "$want" ] || bad="$bad [through the link: $got]"
grep -q '/opt/umbravox' ` + AT10Dir + `/ld.err && bad="$bad [LD_DEBUG reached the bundled loader: $(grep /opt/umbravox ` + AT10Dir + `/ld.err | head -n 2)]"
env -i HOME=/root PATH=/run/current-system/sw/bin LD_DEBUG=libs '` + P + `/lib/ld-linux-x86-64.so.2' --inhibit-cache --library-path '` + P + `/lib' '` + P + `/libexec/umbravox' --version > ` + AT10Dir + `/ctl.out 2> ` + AT10Dir + `/ctl.err
grep -q '/opt/umbravox' ` + AT10Dir + `/ctl.err || bad="$bad [control: LD_DEBUG is not honoured by the direct loader run]"
grep -qx "$want" ` + AT10Dir + `/ctl.out || bad="$bad [control: the direct run does not report the version]"
head -n 1 /root/bin/umbravox >/dev/null
[ -L /root/bin/umbravox ] || bad="$bad [/root/bin/umbravox is not a link]"
[ -z "$bad" ] || { echo "not as required:$bad"; exit 1; }
echo "through the link with LD_* set: $got; no debug line names the package; control: $(grep -c /opt/umbravox ` + AT10Dir + `/ctl.err) LD_DEBUG lines name it in the direct run"
`
}
