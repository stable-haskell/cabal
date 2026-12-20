/* Mode query for MicroHs handles, for the MHS (MicroHs) build of Cabal.
 *
 * MicroHs has no 'hSetBinaryMode' and exposes no Haskell-level query
 * for a handle's text/binary mode.  A text-mode handle (opened with
 * 'openFile') carries the UTF-8 transducer layer (@c_add_utf8@) on top
 * of the raw file layer; a binary-mode handle (opened with
 * 'openBinaryFile') is the raw file layer itself.  The transducer
 * layer does not implement block reads/writes, so 'BS.hPut' and
 * 'BS.hGetContents' silently corrupt non-ASCII bytes through it (see
 * "Distribution.Compat.Internal.MhsProcess").
 *
 * The outermost BFILE of each kind is identified by its @getb@
 * implementation: the transducer's is @getb_utf8@.  This depends on
 * the MicroHs 0.16.12.0 runtime layout (the method table starts the
 * @BFILE@ struct, see @src/runtime/bfile.c@): a runtime upgrade that
 * moves it breaks this probe, and the @T4b@ capture tests cover both
 * handle kinds to catch that.
 *
 * On non-MHS toolchains (and when @__MHS__@ is unset) this compiles
 * to a stub that is never called.
 */
#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include "mhs_handle.h"

#ifdef __MHS__
#include "config.h"
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#if !defined(_WIN32)
#include <errno.h>
#include <fcntl.h>    /* fcntl, F_OFD_SETLK / F_OFD_SETLKW on Linux */
#include <sys/file.h> /* flock */
#include <unistd.h>   /* fileno */
#endif

#if defined(WANT_OVERFLOW)
/* MicroHs >= 0.18.3.0: runtime exports representation-independent
 * bfile_fd / bfile_is_text and adds setfilesizeb / seekb to BFILE. */
struct mhs_bfile_mets_018 {
  int (*getb)(void *);
  void (*ungetb)(int, void *);
  void (*putb)(int, void *);
  void (*flushb)(void *);
  void (*closeb)(void *);
  size_t (*readb)(uint8_t *, size_t, void *);
  size_t (*writeb)(const uint8_t *, size_t, void *);
  int (*isattyb)(void *);
  int64_t (*filesizeb)(void *);
  int (*setfilesizeb)(int64_t, void *);
  int64_t (*seekb)(int64_t, int, void *);
};

extern int bfile_fd(void *);
extern int bfile_is_text(void *);

int
mhs_handle_is_text(void *p)
{
  return bfile_is_text(p);
}

#if !defined(_WIN32)
static int
mhs_handle_get_fd(void *p)
{
  int fd = bfile_fd(p);
  if (fd < 0)
    errno = EBADF;
  return fd;
}
#endif

int
mhs_handle_seek(void *p, int whence, int64_t offset)
{
  struct mhs_bfile_mets_018 *bp = (struct mhs_bfile_mets_018 *)p;
  if (!bp || !bp->seekb)
    return -1;
  int c_whence = SEEK_SET;
  if (whence == 1)
    c_whence = SEEK_CUR;
  else if (whence == 2)
    c_whence = SEEK_END;
  return bp->seekb(offset, c_whence, p) >= 0 ? 0 : -1;
}
#else
/* MicroHs 0.16.12.0 .. 0.17.x runtime symbols (src/runtime/bfile.c). */
struct mhs_bfile_mets {
  int (*getb)(void *);
  void (*ungetb)(int, void *);
  void (*putb)(int, void *);
  void (*flushb)(void *);
  void (*closeb)(void *);
  size_t (*readb)(uint8_t *, size_t, void *);
  size_t (*writeb)(const uint8_t *, size_t, void *);
  int (*isattyb)(void *);
  int64_t (*filesizeb)(void *);
};

struct mhs_bfile_file {
  struct mhs_bfile_mets mets;
  FILE *file;
};

struct mhs_bfile_utf8 {
  struct mhs_bfile_mets mets;
  struct mhs_bfile_mets *bfile;
  int unget;
  uint8_t pend[3];
  int npend;
};

extern int getb_utf8(void *);
extern int getb_file(void *);

int
mhs_handle_is_text(void *p)
{
  return ((struct mhs_bfile_mets *)p)->getb == getb_utf8;
}

/* The stdio FILE of the raw file layer under a MicroHs BFILE
 * handle, unwrapping the UTF-8 transducer layer if present. */
static FILE *
mhs_handle_file(void *p)
{
  struct mhs_bfile_mets *bp = (struct mhs_bfile_mets *)p;
  if (!bp)
    return NULL;
  if (bp->getb == getb_utf8) {
    bp = ((struct mhs_bfile_utf8 *)bp)->bfile;
  }
  if (!bp || bp->getb != getb_file)
    return NULL;
  return ((struct mhs_bfile_file *)bp)->file;
}

#if !defined(_WIN32)
static int
mhs_handle_get_fd(void *p)
{
  FILE *f = mhs_handle_file(p);
  if (!f) {
    errno = EBADF;
    return -1;
  }
  return fileno(f);
}
#endif

int
mhs_handle_seek(void *p, int whence, int64_t offset)
{
  struct mhs_bfile_mets *top = (struct mhs_bfile_mets *)p;
  if (top && top->getb == getb_utf8) {
    struct mhs_bfile_utf8 *u = (struct mhs_bfile_utf8 *)top;
    u->unget = -1;
    u->npend = 0;
  }
  FILE *f = mhs_handle_file(p);
  if (!f)
    return -1;
  int c_whence = SEEK_SET;
  if (whence == 1)
    c_whence = SEEK_CUR;
  else if (whence == 2)
    c_whence = SEEK_END;
#if defined(_WIN32)
  return _fseeki64(f, (__int64)offset, c_whence);
#else
  return fseeko(f, (off_t)offset, c_whence);
#endif
}
#endif

#if defined(_WIN32)
int
mhs_handle_flock(void *p, int exclusive, int nonblocking)
{
  (void)p; (void)exclusive; (void)nonblocking;
  return -1;
}

int
mhs_handle_funlock(void *p)
{
  (void)p;
  return -1;
}
#else
int
mhs_handle_flock(void *p, int exclusive, int nonblocking)
{
  int fd = mhs_handle_get_fd(p);
  if (fd < 0)
    return -1;
#if defined(__linux__) && defined(F_OFD_SETLK) && defined(F_OFD_SETLKW)
  /* Match GHC.IO.Handle.Lock.LinuxOFD so cabal-mhs and GHC-built cabal
   * contend on the same lock table when sharing a store directory. */
  struct flock fl;
  fl.l_type = (short)(exclusive ? F_WRLCK : F_RDLCK);
  fl.l_whence = SEEK_SET;
  fl.l_start = 0;
  fl.l_len = 0;
  fl.l_pid = 0;
  int cmd = nonblocking ? F_OFD_SETLK : F_OFD_SETLKW;
  for (;;) {
    if (fcntl(fd, cmd, &fl) == 0)
      return 0;
    if (errno == EINTR && !nonblocking)
      continue;
    if (nonblocking && (errno == EACCES || errno == EAGAIN))
      return 1;
    if (errno == EINVAL)
      break; /* kernel lacks OFD locks; fall back to flock(2) */
    return -1;
  }
#endif
  int op = (exclusive ? LOCK_EX : LOCK_SH) | (nonblocking ? LOCK_NB : 0);
  for (;;) {
    if (flock(fd, op) == 0)
      return 0;
    if (errno == EINTR && !nonblocking)
      continue;
    if (nonblocking && (errno == EWOULDBLOCK || errno == EAGAIN))
      return 1;
    return -1;
  }
}

int
mhs_handle_funlock(void *p)
{
  int fd = mhs_handle_get_fd(p);
  if (fd < 0)
    return -1;
#if defined(__linux__) && defined(F_OFD_SETLK)
  struct flock fl;
  fl.l_type = F_UNLCK;
  fl.l_whence = SEEK_SET;
  fl.l_start = 0;
  fl.l_len = 0;
  fl.l_pid = 0;
  for (;;) {
    if (fcntl(fd, F_OFD_SETLK, &fl) == 0)
      return 0;
    if (errno == EINTR)
      continue;
    if (errno == EINVAL)
      break;
    return -1;
  }
#endif
  for (;;) {
    if (flock(fd, LOCK_UN) == 0)
      return 0;
    if (errno != EINTR)
      return -1;
  }
}
#endif
#else
int
mhs_handle_is_text(void *p)
{
  (void)p;
  return 0;
}

int
mhs_handle_seek(void *p, int whence, int64_t offset)
{
  (void)p;
  (void)whence;
  (void)offset;
  return -1;
}

int
mhs_handle_flock(void *p, int exclusive, int nonblocking)
{
  (void)p; (void)exclusive; (void)nonblocking;
  return -1;
}

int
mhs_handle_funlock(void *p)
{
  (void)p;
  return -1;
}
#endif
