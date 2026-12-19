#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
#
# Template of the package launchers bin/umbravox and bin/umbravox-headless;
# scripts/dist-package-linux.sh fills @VERSION@, @TARGET@ and @EXE@.
#
# UmbraVOX @VERSION@ (@TARGET@, strict profile): runs the bundled executable
# through the bundled glibc loader with only the bundled libraries.
#
# Owner decision REV-D4 (review R09, R10):
#  * Every LD_* variable is removed from the environment before anything
#    else is started, so neither the bundled loader nor UmbraVOX takes any
#    input from it: no LD_PRELOAD, LD_LIBRARY_PATH, LD_AUDIT, LD_DEBUG,
#    LD_SHOW_AUXV, LD_BIND_NOW, ... UmbraVOX reads no environment variables
#    (owner decision S2). Everything else of the environment is passed on.
#  * The package is located through this launcher's REAL path: every
#    symbolic link on the way is followed (a chain of at most 40, as the
#    kernel allows), so a link to the launcher from anywhere starts the
#    package the link leads into, and a relocated package needs no edit.
#
# POSIX sh and readlink (the one way to read a link's target; the only
# external command, started after the clearing). Nothing of the package is
# needed before the exec.
#
# Residual, inherent to a "#!/bin/sh" launcher: the system's loader starts
# the interpreter itself with the user's environment before this script
# runs (LD_TRACE_LOADED_OBJECTS=1 stops every script on the system, LD_DEBUG
# or LD_SHOW_AUXV print their lines for the interpreter's own start). Only a
# compiled launcher could close that; it is not part of REV-D4.

# R10: remove every LD_* variable. `set` lists the shell's variables as
# NAME=value words, inherited ones included; globbing is off so a value is
# never expanded; only a whole identifier between LD_ and = is unset, so a
# fragment of a multi-word value can name nothing else.
set -f
for entry in $(set); do
  case $entry in
    LD_=*|LD_[ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_]*=*)
      unset "${entry%%=*}" ;;
  esac
done

# R09: the real path of this launcher.
self=$0
case $self in -*) self=./$self ;; esac
hops=0
while [ -L "$self" ]; do
  hops=$((hops + 1))
  if [ "$hops" -gt 40 ]; then
    printf '%s: too many levels of symbolic links\n' "$0" >&2
    exit 126
  fi
  target=$(readlink "$self") || exit 126
  case $self in */*) dir=${self%/*} ;; *) dir=. ;; esac
  [ -n "$dir" ] || dir=/
  case $target in
    /*) self=$target ;;
    *) self=$dir/$target ;;
  esac
done

# The package root is the parent of the launcher's directory. cd -P: the
# shell must resolve the physical directory, not strip a ".." after a
# symbolic link to a directory lexically (which would leave the package).
case $self in */*) dir=${self%/*} ;; *) dir=. ;; esac
[ -n "$dir" ] || dir=/
here=$(CDPATH= cd -P -- "$dir/.." && pwd -P) || exit 126

exec "$here/lib/ld-linux-x86-64.so.2" --inhibit-cache --library-path "$here/lib" \
  --argv0 "$0" "$here/libexec/@EXE@" "$@"
