/* SPDX-License-Identifier: Apache-2.0 */
/*
 * csrc/process_dumpable.c — hand-written adapter (AT-10, owner decision
 * 2026-12-15): mark the process non-dumpable.  Its review is on the owner's
 * MVP review list (csrc/PROVENANCE.tsv, origin "own").
 *
 * prctl(2) is variadic, and a variadic C function cannot be called portably
 * through the Haskell FFI's ccall, so these two fixed-arity functions wrap
 * it.  On Linux, PR_SET_DUMPABLE 0:
 *   - refuses core dumps of the process (with the zero core-file limit that
 *     UmbraVox.App.CoreDump also sets);
 *   - refuses ptrace attach and process_vm_readv by other processes of the
 *     same user (CAP_SYS_PTRACE, i.e. root, is still allowed);
 *   - makes the process's /proc/<pid> entries owned by root, so the same
 *     user cannot read /proc/<pid>/mem or environ.
 *
 * umbravox_set_nondumpable: 0 on success, -1 on failure (errno set), 1 where
 *   the platform has no such control (not Linux).
 * umbravox_get_dumpable: the PR_GET_DUMPABLE value (0, 1 or 2), -1 on
 *   failure or where the platform has no such control.
 */

#if defined(__linux__)

#include <sys/prctl.h>

int umbravox_set_nondumpable(void) {
    return prctl(PR_SET_DUMPABLE, 0L, 0L, 0L, 0L) == 0 ? 0 : -1;
}

int umbravox_get_dumpable(void) {
    return prctl(PR_GET_DUMPABLE, 0L, 0L, 0L, 0L);
}

#else

int umbravox_set_nondumpable(void) { return 1; }

int umbravox_get_dumpable(void) { return -1; }

#endif
