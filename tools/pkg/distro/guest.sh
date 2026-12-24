#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Runs as root in the unmodified Debian image of `./uv vm distro`, from the
# package disk. Everything of the package runs as the ordinary user "umb".
#   guest.sh prepare PACKAGE SHA256 ROOTDIR   facts, checks, install
#   guest.sh start                            the client on /dev/hvc0
#   guest.sh exit-status | maps | written
# "DR key value" lines are the facts the host records.
set -u
disk=/mnt/pkg
user=umb
home=/home/$user
state=/root/distro

die() { echo "DR-FAIL $*"; exit 1; }
fact() { printf 'DR %s %s\n' "$1" "$2"; }
asuser() { runuser -u "$user" -- env -i HOME="$home" TERM=xterm-256color LANG=C.UTF-8 PATH=/usr/bin:/bin "$@"; }

facts() {
    fact distribution "$(. /etc/os-release && echo "$PRETTY_NAME")"
    fact debian_version "$(cat /etc/debian_version)"
    fact kernel "$(uname -r)"
    fact glibc "$(getconf GNU_LIBC_VERSION)"
    fact cpu_model "$(sed -n 's/^model name[^:]*: //p' /proc/cpuinfo | head -n 1)"
}

check_machine() {
    local flags
    flags=" $(sed -n 's/^flags[^:]*: //p' /proc/cpuinfo | head -n 1) "
    case $flags in *" sse4_2 "*) ;; *) die "the CPU has no SSE4.2" ;; esac
    case $flags in *" aes "*|*" avx "*|*" avx2 "*) die "the CPU has AES-NI or AVX" ;; esac
    fact cpu_flags "sse4_2, no aes, no avx, no avx2"
    [ "$(ls /sys/class/net)" = lo ] || die "network devices besides lo: $(ls /sys/class/net | tr '\n' ' ')"
    [ ! -e /nix ] || die "/nix exists"
}

install_package() { # PACKAGE SHA256 ROOTDIR
    local got launcher=$home/$3/bin/umbravox
    id "$user" >/dev/null 2>&1 || useradd -m -s /bin/bash "$user" || die "no user"
    (cd "$disk" && asuser sha256sum --check --strict SHA256SUMS) || die "SHA256SUMS does not match"
    got=$(asuser sha256sum "$disk/$1" | cut -d' ' -f1)
    [ "$got" = "$2" ] || die "package digest $got, expected $2"
    fact package_sha256 "$got"
    asuser tar -C "$home" -xzf "$disk/$1" || die "unpacking failed"
    asuser "$launcher" --version > "$state/version" || die "--version failed"
    fact version "$(head -n 1 "$state/version")"
    asuser "$launcher" --help > "$state/help" || die "--help failed"
    grep -q -- --data "$state/help" || die "--help does not name --data"
    [ ! -e "$home/.umbravox" ] || die "--version or --help made a data folder"
    printf '%s\n' "$home/$3" > "$state/root"
}

# newer lists what the user owns that changed after the marker, on the root
# file system and on the memory file systems a program can write to.
newer() {
    local d dirs=(/)
    for d in /tmp /var/tmp /dev/shm /run; do [ -d "$d" ] && dirs+=("$d"); done
    find "${dirs[@]}" -xdev -user "$user" -newer "$state/marker" -print 2>/dev/null | sort -u
}

prepare() {
    mkdir -p "$state"
    facts
    check_machine
    install_package "$@"
    : > "$state/marker"
    sleep 1
    asuser touch /tmp/drcontrol /dev/shm/drcontrol
    [ "$(newer | grep -c drcontrol)" = 2 ] || die "control: the search misses a written file"
    rm -f /tmp/drcontrol /dev/shm/drcontrol
}

start() {
    [ -c /dev/hvc0 ] || die "no /dev/hvc0"
    systemctl mask --runtime --now serial-getty@hvc0.service >/dev/null 2>&1
    rm -f "$state/exit"
    local bin
    bin=$(cat "$state/root")/bin/umbravox
    (setsid --ctty --wait sh -c 'stty rows 40 cols 132 && exec "$@"' sh \
        runuser -u "$user" -- env -i HOME="$home" TERM=xterm-256color LANG=C.UTF-8 PATH=/usr/bin:/bin "$bin" \
        </dev/hvc0 >/dev/hvc0 2>&1; echo $? > "$state/exit") >/dev/null 2>&1 &
}

exit_status() {
    local i
    for i in $(seq 1 120); do
        [ -s "$state/exit" ] && { fact exit "$(cat "$state/exit")"; return; }
        sleep 1
    done
    die "the client did not end"
}

maps() {
    local pid
    pid=$(pgrep -u "$user" -f libexec/umbravox | head -n 1)
    [ -n "$pid" ] || die "no client process"
    awk '$6 ~ /^\// { print "DR map " $6 }' "/proc/$pid/maps" | sort -u
}

written() { newer | sed 's/^/DR wrote /'; }

case ${1-} in
    prepare) shift; prepare "$@" ;;
    start) start ;;
    exit-status) exit_status ;;
    maps) maps ;;
    written) written ;;
    *) die "unknown phase" ;;
esac
