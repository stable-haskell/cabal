/* Prototypes for the MicroHs POSIX helpers in mhs_posix.c,
 * plus the libc function used through a bare 'foreign import ccall'
 * import (which MicroHs resolves without a C header in scope).
 *
 * MicroHs emits a call for every 'foreign import ccall' into its
 * generated C file, which is compiled as its own translation unit;
 * without these prototypes the implicit declarations are rejected
 * (and would be unsound for pointer-sized types).
 *
 * The libc declaration below uses the actual platform type
 * ('mode_t') from the standard header rather than a hand-written
 * approximation, so this header never conflicts with the system
 * headers on macOS or Linux.  Include this header via a
 * header-qualified import, e.g.
 *   foreign import ccall "mhs_posix.h mhs_path_kind" ...
 */
#ifndef MHS_POSIX_H
#define MHS_POSIX_H

#include <sys/stat.h> /* chmod, mode_t */

int mhs_path_kind(const char *path, int follow);
int mhs_create_exclusive(const char *path, mode_t mode);
int mhs_path_mode(const char *path, long *mode);
int mhs_path_mtime(const char *path, long *mtime_sec);
int mhs_path_mtime_ns(const char *path, long *mtime_sec, long *mtime_nsec);
int mhs_set_mtime(const char *path, long mtime_sec);
int mhs_set_mtime_ns(const char *path, long mtime_sec, long mtime_nsec);

/* libc function used through a bare foreign import */
int chmod(const char *path, mode_t mode);

#endif /* MHS_POSIX_H */
